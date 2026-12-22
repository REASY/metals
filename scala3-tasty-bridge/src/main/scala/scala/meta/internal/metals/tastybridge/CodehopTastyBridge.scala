package scala.meta.internal.metals.tastybridge

import java.io.File
import java.nio.file.Paths
import java.util.IdentityHashMap
import java.util.zip.ZipFile
import scala.collection.mutable
import scala.util.control.NonFatal
import dotty.tools.dotc.CompilationUnit
import dotty.tools.dotc.Compiler
import dotty.tools.dotc.Driver
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.Symbols
import dotty.tools.dotc.core.TypeErasure
import dotty.tools.dotc.core.Types
import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.fromtasty.ReadTasty
import dotty.tools.dotc.fromtasty.TASTYCompilationUnit
import dotty.tools.dotc.fromtasty.TASTYCompiler
import dotty.tools.dotc.reporting.StoreReporter
import dotty.tools.dotc.semanticdb.CodehopSymbolNamer
import dotty.tools.io.AbstractFile
import dotty.tools.io.NoAbstractFile
import scala.quoted.Quotes
import scala.quoted.runtime.impl.QuotesImpl

/**
 * Self-contained Scala 3.3.9-compiled TASTy inspection bridge.
 *
 * Loaded inside a per-target isolated URLClassLoader alongside the target's
 * Scala 3 compiler jars. Communicates exclusively via UTF-8 JSON strings so
 * zero Scala/compiler classes cross the classloader boundary.
 */
object CodehopTastyBridge {

  private val MaxVisitedNodes = 100000
  private val MaxSupertypeChain = 32
  private val MaxOpenZipFiles = 64

  private final case class LspPos(line: Int, character: Int)
  private final case class Request(
      uri: String,
      sourceText: String,
      platform: String,
      classpath: List[String],
      outputRoot: String,
      workspaceRoot: String,
      tastyFiles: List[String],
      positions: List[LspPos],
      timeoutMs: Long,
  )

  private final case class BatchDoc(
      uri: String,
      sourceText: String,
      tastyFiles: List[String],
      positions: List[LspPos],
  )

  private final case class BatchRequest(
      platform: String,
      classpath: List[String],
      outputRoot: String,
      workspaceRoot: String,
      timeoutMs: Long,
      documents: List[BatchDoc],
  )

  private final class DocState(
      val doc: BatchDoc,
      val lineStarts: Array[Int],
      val requestedOffsets: Array[Int],
  ) {
    val candidates = mutable.ArrayBuffer.empty[CallCandidate]
    val inlineds = mutable.ArrayBuffer.empty[InlinedSpan]
    var visited: Int = 0
    var boundExceeded: Boolean = false
    var timedOut: Boolean = false
    var staleProduct: Boolean = false
    var unitsInspected: Int = 0
    var emptyTreeUnits: Int = 0
    var colliding: Boolean = false

    def hasRequestedOffsetIn(start: Int, end: Int): Boolean = {
      if (requestedOffsets.length == 0 || start >= end) return false
      val idx = java.util.Arrays.binarySearch(requestedOffsets, start)
      if (idx >= 0) true
      else {
        val ins = -(idx + 1)
        ins < requestedOffsets.length && requestedOffsets(ins) < end
      }
    }
  }

  private final case class DocOutcome(
      uri: String,
      status: String,
      reason: Option[String],
      positions: List[LspPos],
      lineStarts: Array[Int],
      codeLength: Int,
      candidates: mutable.ArrayBuffer[CallCandidate],
      inlineds: mutable.ArrayBuffer[InlinedSpan],
  )

  /** Batch-scoped LRU ZipFile cache with bounded open FDs, closed unconditionally in finally. */
  private final class BatchZipFileCache {
    private val openJars =
      new java.util.LinkedHashMap[String, Option[ZipFile]](
        MaxOpenZipFiles + 2,
        0.75f,
        true,
      ) {
        override def removeEldestEntry(
            eldest: java.util.Map.Entry[String, Option[ZipFile]]
        ): Boolean = {
          if (size() > MaxOpenZipFiles) {
            eldest.getValue.foreach { zf =>
              try zf.close()
              catch { case _: Throwable => () }
            }
            true
          } else false
        }
      }
    private val entryCache = mutable.HashMap.empty[(String, String), Boolean]

    def entryExists(jarPath: String, entryPath: String): Boolean =
      entryCache.getOrElseUpdate(
        (jarPath, entryPath), {
          val existing = openJars.get(jarPath)
          val zfOpt =
            if (existing != null) existing
            else {
              val opened =
                try Some(new ZipFile(jarPath))
                catch { case _: Throwable => None }
              openJars.put(jarPath, opened)
              opened
            }
          zfOpt match {
            case Some(zf) =>
              try zf.getEntry(entryPath) != null
              catch { case _: Throwable => false }
            case None => false
          }
        },
      )

    def close(): Unit = {
      val it = openJars.values().iterator()
      while (it.hasNext) {
        it.next().foreach { zf =>
          try zf.close()
          catch { case _: Throwable => () }
        }
      }
      openJars.clear()
      entryCache.clear()
    }
  }

  private final case class InlinedSpan(
      tokenStart: Int,
      tokenEnd: Int,
      exprStart: Int,
      exprEnd: Int,
      status: String,
      reason: String,
  )

  private final case class SelectedCallableData(
      semanticdbSymbol: String,
      ownerSymbol: String,
      binaryOwner: Option[String],
      memberName: String,
      erasedJvmDescriptor: Option[String],
      isConstructor: Boolean,
      isSyntheticApply: Boolean,
      isAbstract: Boolean,
      isFinal: Boolean,
      isStatic: Boolean,
      isPrivate: Boolean,
      isPrivateThis: Boolean,
      isDefaultMethod: Boolean,
      isNative: Boolean,
      isSynthetic: Boolean,
      isMacro: Boolean,
      isInline: Boolean,
      isTransparent: Boolean,
      isOwnerInterface: Boolean,
      isOwnerFinal: Boolean,
      isOwnerObject: Boolean,
      isJavaDefined: Boolean,
      originKind: String,
      originContainerPath: Option[String],
      originEntryPath: Option[String],
      originJdkModule: Option[String],
      receiver: Option[ReceiverData],
  )

  private final case class ReceiverData(
      ownerSymbol: String,
      binaryOwner: Option[String],
      relationshipKind: String,
      supertypeChain: List[String],
  )

  private final case class CallCandidate(
      tokenStart: Int,
      tokenEnd: Int,
      exprStart: Int,
      exprEnd: Int,
      allocStart: Int,
      callable: SelectedCallableData,
  )

  /** Static entrypoint invoked via reflection from Metals (single document). */
  def inspect(requestJson: String): String = {
    try {
      val req = parseRequest(requestJson)
      runSingleInspection(req)
    } catch {
      case t: Throwable =>
        errorResponseJson(
          "UNAVAILABLE",
          s"BRIDGE_EXCEPTION:${t.getClass.getSimpleName}:${Option(t.getMessage).getOrElse("")}",
        )
    }
  }

  /** Static entrypoint invoked via reflection from Metals (multi-document batch). */
  def inspectBatch(batchRequestJson: String): String = {
    try {
      val req = parseBatchRequest(batchRequestJson)
      runBatchInspection(req)
    } catch {
      case t: Throwable =>
        renderBatchResponseJson(
          "UNAVAILABLE",
          Some(
            s"BRIDGE_EXCEPTION:${t.getClass.getSimpleName}:${Option(t.getMessage).getOrElse("")}"
          ),
          IndexedSeq.empty,
        )
    }
  }

  private def computeLineStarts(code: String): Array[Int] = {
    val buf = mutable.ArrayBuffer[Int](0)
    var i = 0
    while (i < code.length) {
      if (code.charAt(i) == '\n') buf += (i + 1)
      i += 1
    }
    buf.toArray
  }

  private def computeRequestedOffsets(
      positions: List[LspPos],
      lineStarts: Array[Int],
      codeLength: Int,
  ): Array[Int] = {
    val buf = mutable.ArrayBuffer.empty[Int]
    positions.foreach { p =>
      lspPositionToOffset(p, lineStarts, codeLength).foreach(buf += _)
    }
    if (buf.isEmpty) Array.emptyIntArray
    else {
      val arr = buf.toArray
      java.util.Arrays.sort(arr)
      var write = 1
      var read = 1
      while (read < arr.length) {
        if (arr(read) != arr(write - 1)) {
          arr(write) = arr(read)
          write += 1
        }
        read += 1
      }
      if (write == arr.length) arr else java.util.Arrays.copyOf(arr, write)
    }
  }

  private def normalizePath(p: String): String =
    if (p == null || p.isEmpty) ""
    else
      try Paths.get(p).toAbsolutePath.normalize().toString.replace('\\', '/')
      catch { case _: Throwable => p.replace('\\', '/') }

  private def canonicalPathOpt(p: String): Option[String] =
    if (p == null || p.isEmpty) None
    else
      try {
        val c = new File(p).getCanonicalPath.replace('\\', '/')
        if (c != null && c.nonEmpty) Some(c) else None
      } catch {
        case _: Throwable => None
      }

  private def computeWorkspaceClassDirs(
      outputRoot: String,
      classpath: List[String],
  ): List[String] =
    (outputRoot :: classpath)
      .filter(e =>
        e != null && e.nonEmpty && !e.endsWith(".jar") && !e.endsWith(".zip")
      )
      .map(_.replace('\\', '/').stripSuffix("/"))
      .distinct
      .sortBy(-_.length)

  private def runSingleInspection(req: Request): String = {
    val deadlineNanos = System.nanoTime() + req.timeoutMs * 1000000L
    val workspaceClassDirs =
      computeWorkspaceClassDirs(req.outputRoot, req.classpath)
    val zipCache = new BatchZipFileCache()
    try {
      val doc = BatchDoc(
        uri = req.uri,
        sourceText = req.sourceText,
        tastyFiles = req.tastyFiles,
        positions = req.positions,
      )
      val outcome = runSingleDocOutcome(
        doc = doc,
        platform = req.platform,
        classpath = req.classpath,
        outputRoot = req.outputRoot,
        workspaceRoot = req.workspaceRoot,
        deadlineNanos = deadlineNanos,
        zipCache = zipCache,
        workspaceClassDirs = workspaceClassDirs,
      )
      renderSingleOutcomeJson(outcome)
    } finally {
      zipCache.close()
    }
  }

  private def runBatchInspection(req: BatchRequest): String = {
    val docs = req.documents.toIndexedSeq
    if (docs.isEmpty) {
      return renderBatchResponseJson("AVAILABLE", None, IndexedSeq.empty)
    }
    val deadlineNanos = System.nanoTime() + req.timeoutMs * 1000000L
    val workspaceClassDirs =
      computeWorkspaceClassDirs(req.outputRoot, req.classpath)
    val zipCache = new BatchZipFileCache()
    try {
      val outcomes = runCompilerPass(
        docs = docs,
        platform = req.platform,
        classpath = req.classpath,
        outputRoot = req.outputRoot,
        workspaceRoot = req.workspaceRoot,
        deadlineNanos = deadlineNanos,
        zipCache = zipCache,
        workspaceClassDirs = workspaceClassDirs,
        allowSingleDocFallback = docs.size > 1,
      )
      if (outcomes.forall(_.status == "TIMEOUT")) {
        renderBatchResponseJson(
          "TIMEOUT",
          Some("TASTY_INSPECTION_TIMEOUT"),
          outcomes,
        )
      } else {
        renderBatchResponseJson("AVAILABLE", None, outcomes)
      }
    } finally {
      zipCache.close()
    }
  }

  private def runSingleDocOutcome(
      doc: BatchDoc,
      platform: String,
      classpath: List[String],
      outputRoot: String,
      workspaceRoot: String,
      deadlineNanos: Long,
      zipCache: BatchZipFileCache,
      workspaceClassDirs: List[String],
  ): DocOutcome = {
    if (
      Thread.currentThread().isInterrupted || System.nanoTime() > deadlineNanos
    ) {
      val lineStarts = computeLineStarts(doc.sourceText)
      DocOutcome(
        uri = doc.uri,
        status = "TIMEOUT",
        reason = Some("TASTY_INSPECTION_TIMEOUT"),
        positions = doc.positions,
        lineStarts = lineStarts,
        codeLength = doc.sourceText.length,
        candidates = mutable.ArrayBuffer.empty,
        inlineds = mutable.ArrayBuffer.empty,
      )
    } else {
      runCompilerPass(
        docs = IndexedSeq(doc),
        platform = platform,
        classpath = classpath,
        outputRoot = outputRoot,
        workspaceRoot = workspaceRoot,
        deadlineNanos = deadlineNanos,
        zipCache = zipCache,
        workspaceClassDirs = workspaceClassDirs,
        allowSingleDocFallback = false,
      ).head
    }
  }

  private def runCompilerPass(
      docs: IndexedSeq[BatchDoc],
      platform: String,
      classpath: List[String],
      outputRoot: String,
      workspaceRoot: String,
      deadlineNanos: Long,
      zipCache: BatchZipFileCache,
      workspaceClassDirs: List[String],
      allowSingleDocFallback: Boolean,
  ): IndexedSeq[DocOutcome] = {
    val docStates: IndexedSeq[DocState] = docs.map { doc =>
      val lineStarts = computeLineStarts(doc.sourceText)
      val requestedOffsets = computeRequestedOffsets(
        doc.positions,
        lineStarts,
        doc.sourceText.length,
      )
      new DocState(doc, lineStarts, requestedOffsets)
    }

    val normOutputRoot = normalizePath(outputRoot).stripSuffix("/")
    val canonOutputRoot = canonicalPathOpt(outputRoot).map(_.stripSuffix("/"))

    def deriveClassName(path: String, root: String): Option[String] =
      if (
        root.nonEmpty && path.startsWith(root + "/") && path.endsWith(".tasty")
      ) {
        val relNoExt =
          path.substring(root.length + 1, path.length - ".tasty".length)
        if (relNoExt.nonEmpty) Some(relNoExt.replace('/', '.')) else None
      } else None

    // Strict duplicate/collision guard across distinct documents in a batch.
    // Tracks both normalized and canonical paths (catching symlink aliases) as
    // well as trailing-`$`-normalized class names (catching Foo.tasty vs Foo$.tasty).
    val tastyPathClaims =
      mutable.HashMap.empty[String, mutable.LinkedHashSet[Int]]
    val classNameClaims =
      mutable.HashMap.empty[String, mutable.LinkedHashSet[Int]]
    val dedupedTastyByDoc: Array[List[String]] =
      Array.ofDim[List[String]](docs.size)

    var di = 0
    while (di < docs.size) {
      val seenInDoc = mutable.LinkedHashSet.empty[String]
      val uniqueFiles = mutable.ListBuffer.empty[String]
      docs(di).tastyFiles.foreach { tf =>
        if (tf != null && tf.nonEmpty) {
          val norm = normalizePath(tf)
          val canonOpt = canonicalPathOpt(tf)
          val dedupKey = canonOpt.getOrElse(norm)
          if (seenInDoc.add(dedupKey)) {
            uniqueFiles += tf
            tastyPathClaims.getOrElseUpdate(
              norm,
              mutable.LinkedHashSet.empty,
            ) += di
            canonOpt.foreach { canon =>
              if (canon != norm) {
                tastyPathClaims.getOrElseUpdate(
                  canon,
                  mutable.LinkedHashSet.empty,
                ) += di
              }
            }
            val cnOpt = deriveClassName(norm, normOutputRoot).orElse(
              for {
                c <- canonOpt
                cr <- canonOutputRoot
                cn <- deriveClassName(c, cr)
              } yield cn
            )
            cnOpt.foreach { cn =>
              classNameClaims.getOrElseUpdate(
                cn.stripSuffix("$"),
                mutable.LinkedHashSet.empty,
              ) += di
            }
          }
        }
      }
      dedupedTastyByDoc(di) = uniqueFiles.toList
      di += 1
    }

    if (docs.size > 1) {
      tastyPathClaims.valuesIterator.foreach { claimants =>
        if (claimants.size > 1)
          claimants.foreach(idx => docStates(idx).colliding = true)
      }
      classNameClaims.valuesIterator.foreach { claimants =>
        if (claimants.size > 1)
          claimants.foreach(idx => docStates(idx).colliding = true)
      }
    }

    val tastyPathToDocIdx = mutable.HashMap.empty[String, Int]
    val classNameToDocIdx = mutable.HashMap.empty[String, Int]
    val batchTastyFiles = mutable.ArrayBuffer.empty[String]

    di = 0
    while (di < docs.size) {
      if (!docStates(di).colliding) {
        dedupedTastyByDoc(di).foreach { tf =>
          batchTastyFiles += tf
          val norm = normalizePath(tf)
          val canonOpt = canonicalPathOpt(tf)
          tastyPathToDocIdx.put(norm, di)
          canonOpt.foreach { canon =>
            if (canon != norm) tastyPathToDocIdx.put(canon, di)
          }
          val cnOpt = deriveClassName(norm, normOutputRoot).orElse(
            for {
              c <- canonOpt
              cr <- canonOutputRoot
              cn <- deriveClassName(c, cr)
            } yield cn
          )
          cnOpt.foreach { cn =>
            classNameToDocIdx.put(cn, di)
          }
        }
      }
      di += 1
    }

    def resolveDocIdxByClassName(rawClassName: String): Option[Int] = {
      if (rawClassName == null || rawClassName.isEmpty) None
      else
        classNameToDocIdx.get(rawClassName).orElse {
          if (rawClassName.endsWith("$")) {
            classNameToDocIdx.get(rawClassName.stripSuffix("$"))
          } else None
        }
    }

    def resolveDocIdxBySourceFile(loaded: CompilationUnit): Option[Int] = {
      if (loaded == null || loaded.source == null || loaded.source.file == null)
        return None
      val af = loaded.source.file
      val raw = Option(af.file).map(_.getAbsolutePath).getOrElse(af.path)
      if (raw == null || raw.isEmpty) return None
      val norm = normalizePath(raw)
      if (norm.endsWith(".tasty")) {
        tastyPathToDocIdx.get(norm)
      } else if (norm.endsWith("$.class")) {
        tastyPathToDocIdx
          .get(norm.stripSuffix("$.class") + ".tasty")
          .orElse(tastyPathToDocIdx.get(norm.stripSuffix(".class") + ".tasty"))
      } else if (norm.endsWith(".class")) {
        tastyPathToDocIdx.get(norm.stripSuffix(".class") + ".tasty")
      } else {
        None
      }
    }

    val unitToDocIdx = new IdentityHashMap[CompilationUnit, java.lang.Integer]()
    var unmappedUnits = 0
    var batchTimedOut = false

    val trackingReadTasty = new ReadTasty {
      override def readTASTY(
          unit: CompilationUnit
      )(using Context): Option[CompilationUnit] = {
        val rawClassNameOpt: Option[String] = unit match {
          case tcu: TASTYCompilationUnit => Option(tcu.className)
          case _ => None
        }
        val loadedOpt = super.readTASTY(unit)
        loadedOpt.foreach { loaded =>
          val resolvedOpt: Option[Int] =
            if (docs.size == 1 && !docStates(0).colliding) Some(0)
            else {
              val byClassName =
                rawClassNameOpt.flatMap(resolveDocIdxByClassName)
              val bySourceFile = resolveDocIdxBySourceFile(loaded)
              (byClassName, bySourceFile) match {
                case (Some(a), Some(b)) if a == b => Some(a)
                case (Some(a), None) => Some(a)
                case (None, Some(b)) => Some(b)
                case _ => None
              }
            }
          resolvedOpt match {
            case Some(docIdx) =>
              unitToDocIdx.put(loaded, java.lang.Integer.valueOf(docIdx))
            case None =>
              unmappedUnits += 1
          }
        }
        loadedOpt
      }
    }

    val inspectionPhase = new Phase {
      override def phaseName: String = "codehopCallsiteSelection"

      override def run(using ctx: Context): Unit = {
        if (batchTimedOut) return
        if (
          Thread.currentThread().isInterrupted || System
            .nanoTime() > deadlineNanos
        ) {
          batchTimedOut = true
          return
        }
        val unit = ctx.compilationUnit
        if (unit == null) return
        val docIdxObj = unitToDocIdx.get(unit)
        val docIdx =
          if (docIdxObj != null) docIdxObj.intValue()
          else if (docs.size == 1 && !docStates(0).colliding) 0
          else {
            resolveDocIdxBySourceFile(unit) match {
              case Some(idx) => idx
              case None =>
                unmappedUnits += 1
                return
            }
          }
        val docState = docStates(docIdx)
        if (
          docState.timedOut || docState.boundExceeded || docState.staleProduct
        ) return
        val rootTree = unit.tpdTree
        if (rootTree == null || rootTree.isEmpty) {
          docState.emptyTreeUnits += 1
          return
        }
        docState.unitsInspected += 1
        val code = docState.doc.sourceText
        val symBuilder = new CodehopSymbolNamer()
        given q: Quotes = QuotesImpl()
        import q.reflect.*

        val rootSpan = rootTree.span
        if (rootSpan.exists && rootSpan.end > code.length) {
          docState.staleProduct = true
          return
        }

        val handled = new IdentityHashMap[AnyRef, java.lang.Boolean]()
        val insertedApplyQualifiers =
          new IdentityHashMap[AnyRef, java.lang.Boolean]()

        def markHandled(t: Tree): Unit =
          handled.put(t.asInstanceOf[AnyRef], java.lang.Boolean.TRUE)
        def isHandled(t: Tree): Boolean =
          handled.containsKey(t.asInstanceOf[AnyRef])

        def tpdOf(t: Tree): tpd.Tree = t.asInstanceOf[tpd.Tree]
        def dsymOf(s: Symbol): Symbols.Symbol = s.asInstanceOf[Symbols.Symbol]

        def spanOf(t: Tree): Option[(Int, Int)] = {
          val sp = tpdOf(t).span
          if (
            !sp.exists || sp.start < 0 || sp.end > code.length || sp.start >= sp.end
          ) None
          else Some((sp.start, sp.end))
        }

        def explicitSelectNameSpan(sel: Select): Option[(Int, Int)] = {
          val sp = tpdOf(sel).span
          if (
            !sp.exists || sp.start < 0 || sp.end > code.length || sp.start >= sp.end
          ) return None
          val qualSp = tpdOf(sel.qualifier).span
          val isApplyName = sel.name == "apply"
          if (
            isApplyName &&
            (sp.isSynthetic || (qualSp.exists && qualSp.start == sp.start && qualSp.end == sp.end))
          ) {
            return None
          }
          val p = sp.point
          if (p < 0 || p >= code.length) return None
          val decoded = sel.name
          if (code.charAt(p) == '`') {
            val close = code.indexOf('`', p + 1)
            if (close > p && close + 1 <= sp.end) Some((p, close + 1))
            else None
          } else if (
            decoded.nonEmpty &&
            p + decoded.length <= code.length &&
            code.regionMatches(p, decoded, 0, decoded.length) &&
            p + decoded.length <= sp.end
          ) {
            Some((p, p + decoded.length))
          } else if (!isApplyName && sp.start <= p && p < sp.end) {
            Some((p, sp.end))
          } else {
            None
          }
        }

        def qualifierTokenSpan(qual: Term): Option[(Int, Int)] =
          qual match {
            case sel: Select => explicitSelectNameSpan(sel).orElse(spanOf(sel))
            case id: Ident => spanOf(id)
            case TypeApply(fun, _) => qualifierTokenSpan(fun)
            case _ => spanOf(qual)
          }

        def calleeTokenSpan(t: Tree): Option[(Int, Int)] =
          t match {
            case Apply(fun, _) => calleeTokenSpan(fun)
            case TypeApply(fun, _) => calleeTokenSpan(fun)
            case Select(New(tpt), _) => spanOf(tpt).orElse(spanOf(t))
            case sel: Select =>
              explicitSelectNameSpan(sel).orElse(
                qualifierTokenSpan(sel.qualifier)
              )
            case id: Ident => spanOf(id)
            case _ => spanOf(t)
          }

        def safeSemanticdbSymbol(s: Symbol): String = {
          val ds = dsymOf(s)
          if (ds == null || !ds.exists) ""
          else
            try {
              val norm =
                if (
                  s.flags.is(Flags.JavaDefined) && s.flags.is(
                    Flags.Module
                  ) && s.companionClass != Symbol.noSymbol
                )
                  dsymOf(s.companionClass)
                else ds
              Option(symBuilder.symbolName(norm)).getOrElse("")
            } catch {
              case _: Throwable => ""
            }
        }

        def jvmInternalName(s: Symbol): Option[String] = {
          if (s == Symbol.noSymbol || s.flags.is(Flags.Package)) return None
          val isJavaDef = s.flags.is(Flags.JavaDefined)
          val isScalaObj = s.flags.is(Flags.Module) && !isJavaDef
          val pkgParts = mutable.ListBuffer.empty[String]
          val clsParts = mutable.ListBuffer.empty[String]
          var cur = s
          var guard = 0
          while (cur != Symbol.noSymbol && !cur.isNoSymbol && guard < 64) {
            guard += 1
            val rawNm = cur.name
            val encodedNm =
              try dsymOf(cur).name.encode.toString
              catch { case _: Throwable => rawNm }
            if (cur.flags.is(Flags.Package)) {
              if (
                rawNm != "<root>" && rawNm != "<empty>" && rawNm != "_root_"
              ) {
                pkgParts.prepend(encodedNm)
              }
            } else if (cur.isClassDef || cur.flags.is(Flags.Module)) {
              val cleaned =
                if (encodedNm.endsWith("$")) encodedNm.stripSuffix("$")
                else encodedNm
              if (cleaned.nonEmpty) clsParts.prepend(cleaned)
            }
            cur = cur.owner
          }
          if (clsParts.isEmpty) None
          else {
            val classSegment =
              clsParts.mkString("$") + (if (isScalaObj) "$" else "")
            val full =
              if (pkgParts.isEmpty) classSegment
              else pkgParts.mkString("/") + "/" + classSegment
            Some(full)
          }
        }

        def classSymToJvmDesc(
            sym: Symbols.Symbol,
            isReturn: Boolean,
        ): Option[String] = {
          val defn = ctx.definitions
          if (sym == null || !sym.exists || !sym.isClass) None
          else if (sym eq defn.UnitClass)
            Some(if (isReturn) "V" else "Lscala/runtime/BoxedUnit;")
          else if (sym eq defn.BooleanClass) Some("Z")
          else if (sym eq defn.ByteClass) Some("B")
          else if (sym eq defn.ShortClass) Some("S")
          else if (sym eq defn.CharClass) Some("C")
          else if (sym eq defn.IntClass) Some("I")
          else if (sym eq defn.LongClass) Some("J")
          else if (sym eq defn.FloatClass) Some("F")
          else if (sym eq defn.DoubleClass) Some("D")
          else if (
            (sym eq defn.AnyClass) ||
            (sym eq defn.MatchableClass) ||
            (sym eq defn.AnyValClass) ||
            (sym eq defn.ObjectClass)
          ) Some("Ljava/lang/Object;")
          else if (sym eq defn.NothingClass) Some("Lscala/runtime/Nothing$;")
          else if (sym eq defn.NullClass) Some("Lscala/runtime/Null$;")
          else if (sym eq defn.BoxedUnitClass) Some("Lscala/runtime/BoxedUnit;")
          else {
            jvmInternalName(sym.asInstanceOf[Symbol])
              .filter(_.nonEmpty)
              .map(n => s"L$n;")
          }
        }

        def flattenMethodType(
            tpe: Types.Type
        ): (List[Types.Type], Types.Type, Boolean) = {
          val params = mutable.ListBuffer.empty[Types.Type]
          var cur = tpe
          var loop = true
          var hasErased = false
          var guard = 0
          while (loop && guard < 32 && cur != null && cur.exists) {
            guard += 1
            cur match {
              case pt: Types.PolyType =>
                cur = pt.resType
              case mt: Types.MethodType =>
                if (mt.hasErasedParams) hasErased = true
                params ++= mt.paramInfos
                cur = mt.resType
              case et: Types.ExprType =>
                cur = et.resType
              case _ =>
                loop = false
            }
          }
          (params.toList, cur, hasErased)
        }

        def erasedTypeToJvmDesc(
            tp: Types.Type,
            isReturn: Boolean,
            depth: Int,
        ): Option[String] = {
          if (tp == null || !tp.exists) return None
          if (depth > 16) return Some("Ljava/lang/Object;")
          val stripped =
            try tp.stripTypeVar
            catch { case _: Throwable => tp }
          stripped match {
            case evt: TypeErasure.ErasedValueType =>
              erasedTypeToJvmDesc(
                evt.erasedUnderlying,
                isReturn = false,
                depth + 1,
              )
            case ja: Types.JavaArrayType =>
              erasedTypeToJvmDesc(ja.elemType, isReturn = false, depth + 1).map(
                "[" + _
              )
            case at: Types.AnnotatedType =>
              erasedTypeToJvmDesc(at.parent, isReturn, depth + 1)
            case tt: Types.ThisType =>
              classSymToJvmDesc(tt.cls, isReturn)
            case ci: Types.ClassInfo =>
              classSymToJvmDesc(ci.cls, isReturn)
            case _: Types.WildcardType | _: Types.ErrorType =>
              None
            case tr: Types.TypeRef =>
              val sym = tr.symbol
              if (sym.isClass) classSymToJvmDesc(sym, isReturn)
              else {
                val next =
                  try tr.translucentSuperType
                  catch { case _: Throwable => tr.hiBound }
                if (next == null || !next.exists || (next eq tr))
                  Some("Ljava/lang/Object;")
                else erasedTypeToJvmDesc(next, isReturn, depth + 1)
              }
            case tpr: Types.TypeParamRef =>
              val hi =
                try tpr.hiBound
                catch { case _: Throwable => Types.NoType }
              if (hi == null || !hi.exists || (hi eq tpr))
                Some("Ljava/lang/Object;")
              else erasedTypeToJvmDesc(hi, isReturn = false, depth + 1)
            case tb: Types.TypeBounds =>
              val hi = tb.hi
              if (hi == null || !hi.exists || (hi eq tb))
                Some("Ljava/lang/Object;")
              else erasedTypeToJvmDesc(hi, isReturn = false, depth + 1)
            case st: Types.SingletonType =>
              val widened = st.widen
              if (widened == null || !widened.exists || (widened eq st)) None
              else erasedTypeToJvmDesc(widened, isReturn, depth + 1)
            case _ =>
              val cs = stripped.classSymbol
              if (cs != null && cs.exists && cs.isClass)
                classSymToJvmDesc(cs, isReturn)
              else None
          }
        }

        def manualTypeToJvmDesc(
            tp: Types.Type,
            isReturn: Boolean,
            isJavaDefined: Boolean,
            depth: Int,
            inArray: Boolean,
        ): Option[String] = {
          if (tp == null || !tp.exists) return None
          if (depth > 16) return Some("Ljava/lang/Object;")
          val defn = ctx.definitions
          val stripped =
            try tp.stripTypeVar
            catch { case _: Throwable => tp }
          stripped match {
            case _: Types.WildcardType | _: Types.ErrorType =>
              None
            case _: Types.ExprType =>
              Some("Lscala/Function0;")
            case evt: TypeErasure.ErasedValueType =>
              manualTypeToJvmDesc(
                evt.erasedUnderlying,
                isReturn = false,
                isJavaDefined,
                depth + 1,
                inArray = false,
              )
            case ja: Types.JavaArrayType =>
              manualTypeToJvmDesc(
                ja.elemType,
                isReturn = false,
                isJavaDefined,
                depth + 1,
                inArray = true,
              ).map("[" + _)
            case at: Types.AnnotatedType =>
              manualTypeToJvmDesc(
                at.parent,
                isReturn,
                isJavaDefined,
                depth + 1,
                inArray,
              )
            case ap: Types.AppliedType =>
              val tyconSym = ap.tycon.typeSymbol
              if (tyconSym eq defn.RepeatedParamClass) {
                if (isJavaDefined) {
                  ap.args.headOption match {
                    case Some(elem) =>
                      manualTypeToJvmDesc(
                        elem,
                        isReturn = false,
                        isJavaDefined,
                        depth + 1,
                        inArray = true,
                      ).map("[" + _)
                    case None => Some("[Ljava/lang/Object;")
                  }
                } else {
                  val seqName = jvmInternalName(
                    defn.SeqClass.asInstanceOf[Symbol]
                  ).getOrElse("scala/collection/immutable/Seq")
                  Some(s"L$seqName;")
                }
              } else if (tyconSym eq defn.ByNameParamClass2x) {
                Some("Lscala/Function0;")
              } else if (tyconSym eq defn.ArrayClass) {
                ap.args.headOption match {
                  case Some(elem) =>
                    val elemDealiased = elem.dealias.widen
                    val elemSym = elemDealiased.typeSymbol
                    if (
                      elemDealiased.isInstanceOf[Types.TypeParamRef] ||
                      elemDealiased.isInstanceOf[Types.TypeBounds] ||
                      (!elemSym.isClass && !isJavaDefined)
                    ) {
                      Some("Ljava/lang/Object;")
                    } else {
                      manualTypeToJvmDesc(
                        elem,
                        isReturn = false,
                        isJavaDefined,
                        depth + 1,
                        inArray = true,
                      ).map("[" + _)
                    }
                  case None => Some("[Ljava/lang/Object;")
                }
              } else {
                manualTypeToJvmDesc(
                  ap.tycon,
                  isReturn,
                  isJavaDefined,
                  depth + 1,
                  inArray,
                )
              }
            case and: Types.AndType =>
              manualTypeToJvmDesc(
                and.tp1,
                isReturn = false,
                isJavaDefined,
                depth + 1,
                inArray,
              )
                .orElse(Some("Ljava/lang/Object;"))
            case _: Types.OrType =>
              Some("Ljava/lang/Object;")
            case tb: Types.TypeBounds =>
              val hi = tb.hi
              if (hi == null || !hi.exists || (hi eq tb))
                Some("Ljava/lang/Object;")
              else
                manualTypeToJvmDesc(
                  hi,
                  isReturn = false,
                  isJavaDefined,
                  depth + 1,
                  inArray,
                )
            case tpProxy: Types.TypeProxy =>
              val dealt =
                try tpProxy.dealias.widen
                catch { case _: Throwable => tpProxy }
              if (dealt ne tpProxy) {
                manualTypeToJvmDesc(
                  dealt,
                  isReturn,
                  isJavaDefined,
                  depth + 1,
                  inArray,
                )
              } else {
                tpProxy match {
                  case tr: Types.TypeRef =>
                    val sym = tr.symbol
                    if (sym.isClass) {
                      classSymToJvmDesc(sym, isReturn)
                    } else {
                      val next =
                        try tr.translucentSuperType
                        catch { case _: Throwable => tr.hiBound }
                      if (next == null || !next.exists || (next eq tr))
                        Some("Ljava/lang/Object;")
                      else
                        manualTypeToJvmDesc(
                          next,
                          isReturn = false,
                          isJavaDefined,
                          depth + 1,
                          inArray,
                        )
                    }
                  case tpr: Types.TypeParamRef =>
                    val hi = tpr.hiBound
                    if (hi == null || !hi.exists || (hi eq tpr))
                      Some("Ljava/lang/Object;")
                    else
                      manualTypeToJvmDesc(
                        hi,
                        isReturn = false,
                        isJavaDefined,
                        depth + 1,
                        inArray,
                      )
                  case _ =>
                    val superTp =
                      try tpProxy.translucentSuperType
                      catch { case _: Throwable => Types.NoType }
                    if (
                      superTp == null || !superTp.exists || (superTp eq tpProxy)
                    ) None
                    else
                      manualTypeToJvmDesc(
                        superTp,
                        isReturn,
                        isJavaDefined,
                        depth + 1,
                        inArray,
                      )
                }
              }
            case ci: Types.ClassInfo =>
              classSymToJvmDesc(ci.cls, isReturn)
            case _ =>
              val cs = stripped.classSymbol
              if (cs != null && cs.exists && cs.isClass)
                classSymToJvmDesc(cs, isReturn)
              else None
          }
        }

        def assembleJvmDescriptor(
            paramDescs: List[Option[String]],
            retDesc: Option[String],
        ): Option[String] = {
          retDesc match {
            case Some(ret) if ret.nonEmpty && !ret.contains("L;") =>
              val sb = new java.lang.StringBuilder()
              sb.append('(')
              val it = paramDescs.iterator
              while (it.hasNext) {
                it.next() match {
                  case Some(p) if p.nonEmpty && !p.contains("L;") =>
                    sb.append(p)
                  case _ =>
                    return None
                }
              }
              sb.append(')')
              sb.append(ret)
              Some(sb.toString)
            case _ =>
              None
          }
        }

        def erasedJvmDescriptor(s: Symbol): Option[String] = {
          try {
            val dsym = dsymOf(s)
            if (dsym == null || !dsym.exists) return None
            val rawInfo = dsym.info
            if (rawInfo == null || !rawInfo.exists) return None

            val erasedInfoOpt: Option[Types.Type] =
              try {
                val transformed = TypeErasure.transformInfo(dsym, rawInfo)
                if (transformed != null && transformed.exists) Some(transformed)
                else None
              } catch {
                case _: Throwable => None
              }

            erasedInfoOpt match {
              case Some(erasedInfo) =>
                val (paramTypes, retType, _) = flattenMethodType(erasedInfo)
                val paramDescs = paramTypes.map(pt =>
                  erasedTypeToJvmDesc(pt, isReturn = false, depth = 0)
                )
                val retDesc =
                  if (s.isClassConstructor) Some("V")
                  else erasedTypeToJvmDesc(retType, isReturn = true, depth = 0)
                assembleJvmDescriptor(paramDescs, retDesc)
              case None =>
                val isJavaDef = s.flags.is(Flags.JavaDefined)
                val (paramTypes, retType, hasErased) = flattenMethodType(
                  rawInfo
                )
                if (hasErased) None
                else {
                  val paramDescs = paramTypes.map(pt =>
                    manualTypeToJvmDesc(
                      pt,
                      isReturn = false,
                      isJavaDefined = isJavaDef,
                      depth = 0,
                      inArray = false,
                    )
                  )
                  val retDesc =
                    if (s.isClassConstructor) Some("V")
                    else
                      manualTypeToJvmDesc(
                        retType,
                        isReturn = true,
                        isJavaDefined = isJavaDef,
                        depth = 0,
                        inArray = false,
                      )
                  assembleJvmDescriptor(paramDescs, retDesc)
                }
            }
          } catch {
            case _: Throwable => None
          }
        }

        def normalizeOwner(rawOwner: Symbol): Symbol =
          if (
            rawOwner.flags.is(Flags.JavaDefined) && rawOwner.flags.is(
              Flags.Module
            ) && rawOwner.companionClass != Symbol.noSymbol
          )
            rawOwner.companionClass
          else if (
            rawOwner.isValDef && rawOwner.flags.is(
              Flags.Module
            ) && rawOwner.moduleClass != Symbol.noSymbol
          )
            rawOwner.moduleClass
          else rawOwner

        def sameOwner(a: Symbol, b: Symbol): Boolean = {
          val na = normalizeOwner(a)
          val nb = normalizeOwner(b)
          na == nb || {
            val sa = safeSemanticdbSymbol(na)
            sa.nonEmpty && sa == safeSemanticdbSymbol(nb)
          }
        }

        def isCompanionPair(a: Symbol, b: Symbol): Boolean = {
          val na = normalizeOwner(a)
          val nb = normalizeOwner(b)
          (na.companionClass != Symbol.noSymbol && sameOwner(
            na.companionClass,
            nb,
          )) ||
          (nb.companionClass != Symbol.noSymbol && sameOwner(
            nb.companionClass,
            na,
          )) ||
          (na.companionModule != Symbol.noSymbol && sameOwner(
            na.companionModule,
            nb,
          )) ||
          (nb.companionModule != Symbol.noSymbol && sameOwner(
            nb.companionModule,
            na,
          ))
        }

        def computeSupertypeChain(
            recvOwner: Symbol,
            targetOwner: Symbol,
            recvOwnerSym: String,
            targetOwnerSym: String,
        ): List[String] = {
          val queue = mutable.Queue[(Symbol, List[Symbol])]()
          val seen = mutable.HashSet[Symbol]()
          queue.enqueue((recvOwner, List(recvOwner)))
          seen += recvOwner
          var found: Option[List[Symbol]] = None
          var steps = 0
          while (queue.nonEmpty && found.isEmpty && steps < 512) {
            steps += 1
            val (cur, path) = queue.dequeue()
            if (path.size < MaxSupertypeChain) {
              val parents: List[Symbol] =
                try {
                  dsymOf(cur).info match {
                    case ci: Types.ClassInfo =>
                      ci.parents
                        .map(_.typeSymbol.asInstanceOf[Symbol])
                        .filter(_ != Symbol.noSymbol)
                    case _ => Nil
                  }
                } catch {
                  case _: Throwable => Nil
                }
              parents.foreach { p =>
                val np = normalizeOwner(p)
                if (sameOwner(np, targetOwner)) {
                  found = Some((np :: path).reverse)
                } else if (!seen.contains(np)) {
                  seen += np
                  queue.enqueue((np, np :: path))
                }
              }
            }
          }
          val syms = found.getOrElse {
            val base =
              try recvOwner.typeRef.baseClasses
              catch { case _: Throwable => Nil }
            val prefix = base.takeWhile(b => !sameOwner(b, targetOwner))
            (prefix :+ targetOwner).take(MaxSupertypeChain)
          }
          val rendered = syms
            .map(safeSemanticdbSymbol)
            .filter(_.nonEmpty)
            .distinct
            .take(MaxSupertypeChain)
          if (rendered.nonEmpty) rendered
          else List(recvOwnerSym, targetOwnerSym).filter(_.nonEmpty).distinct
        }

        def extractConcreteReceiverSymbol(
            dtpe: Types.Type,
            targetOwner: Symbol,
            visited: Set[Symbols.Symbol] = Set.empty,
            depth: Int = 0,
        ): Symbol = {
          if (depth > 32 || dtpe == null || !dtpe.exists) return Symbol.noSymbol
          val norm =
            try dtpe.widen.dealias
            catch { case _: Throwable => return Symbol.noSymbol }
          norm match {
            case and: Types.AndType =>
              val parts = List(and.tp1, and.tp2).flatMap { p =>
                val sym = extractConcreteReceiverSymbol(
                  p,
                  targetOwner,
                  visited,
                  depth + 1,
                )
                if (sym != Symbol.noSymbol) Some(sym) else None
              }
              parts
                .find(s => sameOwner(normalizeOwner(s), targetOwner))
                .orElse(parts.find { s =>
                  try
                    normalizeOwner(s).typeRef.baseClasses
                      .exists(b => sameOwner(b, targetOwner))
                  catch { case _: Throwable => false }
                })
                .orElse(parts.headOption)
                .getOrElse(Symbol.noSymbol)
            case ref: Types.RefinedType =>
              extractConcreteReceiverSymbol(
                ref.parent,
                targetOwner,
                visited,
                depth + 1,
              )
            case tb: Types.TypeBounds =>
              extractConcreteReceiverSymbol(
                tb.hi,
                targetOwner,
                visited,
                depth + 1,
              )
            case tpr: Types.TypeParamRef =>
              val hi =
                try tpr.hiBound
                catch { case _: Throwable => Types.NoType }
              if (hi != null && hi.exists && (hi ne tpr))
                extractConcreteReceiverSymbol(
                  hi,
                  targetOwner,
                  visited,
                  depth + 1,
                )
              else Symbol.noSymbol
            case tr: Types.TypeRef =>
              val dsym = tr.symbol
              if (dsym == null || !dsym.exists) Symbol.noSymbol
              else if (dsym.isClass) dsym.asInstanceOf[Symbol]
              else if (visited.contains(dsym)) Symbol.noSymbol
              else {
                val next =
                  try tr.translucentSuperType
                  catch { case _: Throwable => tr.hiBound }
                if (next != null && next.exists && (next ne tr))
                  extractConcreteReceiverSymbol(
                    next,
                    targetOwner,
                    visited + dsym,
                    depth + 1,
                  )
                else Symbol.noSymbol
              }
            case _ =>
              val dsym =
                try norm.typeSymbol
                catch { case _: Throwable => Symbols.NoSymbol }
              if (dsym == null || !dsym.exists) Symbol.noSymbol
              else if (dsym.isClass) dsym.asInstanceOf[Symbol]
              else if (visited.contains(dsym)) Symbol.noSymbol
              else {
                val hi =
                  try norm.hiBound
                  catch { case _: Throwable => Types.NoType }
                if (hi != null && hi.exists && (hi ne norm))
                  extractConcreteReceiverSymbol(
                    hi,
                    targetOwner,
                    visited + dsym,
                    depth + 1,
                  )
                else Symbol.noSymbol
              }
          }
        }

        def buildReceiver(
            qualOpt: Option[Term],
            sym: Symbol,
            targetOwner: Symbol,
            targetOwnerSym: String,
        ): Option[ReceiverData] = {
          if (sym.isClassConstructor) return None
          qualOpt match {
            case Some(qual) =>
              val qSym = qual.symbol
              if (qSym != Symbol.noSymbol && qSym.flags.is(Flags.Package))
                return None
              val rawRecv =
                try extractConcreteReceiverSymbol(tpdOf(qual).tpe, targetOwner)
                catch { case _: Throwable => Symbol.noSymbol }
              if (rawRecv == Symbol.noSymbol || rawRecv.flags.is(Flags.Package))
                None
              else {
                val recvOwner = normalizeOwner(rawRecv)
                Some(receiverData(recvOwner, targetOwner, targetOwnerSym))
              }
            case None =>
              if (
                targetOwner.flags
                  .is(Flags.Module) && !targetOwner.flags.is(Flags.Package)
              ) {
                Some(receiverData(targetOwner, targetOwner, targetOwnerSym))
              } else None
          }
        }

        def receiverData(
            recvOwner: Symbol,
            targetOwner: Symbol,
            targetOwnerSym: String,
        ): ReceiverData = {
          val recvOwnerSym = safeSemanticdbSymbol(recvOwner)
          val recvBinary = jvmInternalName(recvOwner)
          val isSub =
            try
              recvOwner.typeRef.baseClasses.exists(b =>
                sameOwner(b, targetOwner)
              )
            catch { case _: Throwable => false }
          val (relKind, chain) =
            if (sameOwner(recvOwner, targetOwner)) ("EXACT_OWNER", Nil)
            else if (isCompanionPair(recvOwner, targetOwner))
              ("COMPANION_OBJECT", Nil)
            else if (isSub)
              (
                "SUBTYPE",
                computeSupertypeChain(
                  recvOwner,
                  targetOwner,
                  recvOwnerSym,
                  targetOwnerSym,
                ),
              )
            else if (recvOwnerSym.nonEmpty) ("UNKNOWN", Nil)
            else ("NONE", Nil)
          ReceiverData(recvOwnerSym, recvBinary, relKind, chain)
        }

        def classifyOrigin(
            s: Symbol,
            owner: Symbol,
            binaryOwner: Option[String],
        ): (String, Option[String], Option[String], Option[String]) = {
          val dsym = dsymOf(s)
          val downer = dsymOf(owner)
          val afCandidates = List(
            safeAssociatedFile(dsym),
            safeAssociatedFile(downer),
            safeAssociatedFile(dsym.topLevelClass),
          ).flatten
          val (kind, containerOpt, entryOpt, jdkModOpt) =
            afCandidates.headOption match {
              case None => ("UNKNOWN", None, None, None)
              case Some(af) =>
                classifyAbstractFile(
                  af,
                  workspaceClassDirs,
                  workspaceRoot,
                  platform,
                )
            }
          val normalizedEntry =
            normalizeJvmTastyOriginEntry(
              platform = platform,
              originKind = kind,
              containerOpt = containerOpt,
              entryOpt = entryOpt,
              binaryOwner = binaryOwner,
              jarHasEntry = zipCache.entryExists,
            )
          (kind, containerOpt, normalizedEntry, jdkModOpt)
        }

        def buildCallable(
            s: Symbol,
            qualOpt: Option[Term],
            insertedApply: Boolean,
        ): Option[SelectedCallableData] = {
          val semSym = safeSemanticdbSymbol(s)
          if (semSym.isEmpty) return None
          val rawOwner = s.owner
          val owner = normalizeOwner(rawOwner)
          val ownerSym = safeSemanticdbSymbol(owner)
          val isJavaDefined = s.flags.is(Flags.JavaDefined)
          val isOwnerObject =
            owner.flags.is(Flags.Module) && !owner.flags.is(Flags.JavaDefined)
          val isOwnerInterface = owner.flags.is(Flags.Trait)
          val isOwnerFinal = owner.flags.is(Flags.Final) || isOwnerObject
          val isConstructor = s.isClassConstructor
          val isStatic =
            s.flags.is(Flags.JavaStatic) ||
              (isJavaDefined && rawOwner.flags.is(Flags.Module))
          val isAbstract =
            s.flags.is(Flags.Deferred) || (!isConstructor && s.flags.is(
              Flags.Abstract
            ))
          val isFinal = s.flags.is(Flags.Final)
          val isPrivate = s.flags.is(Flags.Private)
          val isPrivateThis = s.flags.is(Flags.PrivateLocal)
          val isDefaultMethod =
            isOwnerInterface && !isAbstract && !isStatic && !isConstructor
          val isNative =
            try
              s.annotations.exists(_.tpe.typeSymbol.fullName == "scala.native")
            catch { case _: Throwable => false }
          val isSynthetic = s.flags.is(Flags.Synthetic)
          val isMacro = s.flags.is(Flags.Macro)
          val isInline = s.flags.is(Flags.Inline)
          val isTransparent = s.flags.is(Flags.Transparent)
          val memberName =
            if (isConstructor) "<init>"
            else
              try dsymOf(s).name.encode.toString
              catch { case _: Throwable => s.name }
          val isSyntheticApply =
            memberName == "apply" && (isSynthetic || insertedApply)
          val binaryOwner = jvmInternalName(owner)
          val descriptor = erasedJvmDescriptor(s)
          val (oKind, oContainer, oEntry, oJdkMod) =
            classifyOrigin(s, owner, binaryOwner)
          val recv = buildReceiver(qualOpt, s, owner, ownerSym)

          Some(
            SelectedCallableData(
              semanticdbSymbol = semSym,
              ownerSymbol = ownerSym,
              binaryOwner = binaryOwner,
              memberName = memberName,
              erasedJvmDescriptor = descriptor,
              isConstructor = isConstructor,
              isSyntheticApply = isSyntheticApply,
              isAbstract = isAbstract,
              isFinal = isFinal,
              isStatic = isStatic,
              isPrivate = isPrivate,
              isPrivateThis = isPrivateThis,
              isDefaultMethod = isDefaultMethod,
              isNative = isNative,
              isSynthetic = isSynthetic,
              isMacro = isMacro,
              isInline = isInline,
              isTransparent = isTransparent,
              isOwnerInterface = isOwnerInterface,
              isOwnerFinal = isOwnerFinal,
              isOwnerObject = isOwnerObject,
              isJavaDefined = isJavaDefined,
              originKind = oKind,
              originContainerPath = oContainer,
              originEntryPath = oEntry,
              originJdkModule = oJdkMod,
              receiver = recv,
            )
          )
        }

        def unwrapApplyChain(outer: Apply): (Term, List[List[Term]]) = {
          val argsBuf = mutable.ListBuffer.empty[List[Term]]
          var cur: Term = outer
          val targetSym = outer.symbol
          var done = false
          while (!done) {
            cur match {
              case a @ Apply(inner @ Apply(_, _), args)
                  if targetSym != Symbol.noSymbol && inner.symbol == targetSym =>
                markHandled(a)
                argsBuf.prepend(args)
                cur = inner
              case a @ Apply(ta @ TypeApply(fun, _), args) =>
                markHandled(a)
                markHandled(ta)
                argsBuf.prepend(args)
                cur = fun
                done = true
              case a @ Apply(fun, args) =>
                markHandled(a)
                argsBuf.prepend(args)
                cur = fun
                done = true
              case _ =>
                done = true
            }
          }
          (cur, argsBuf.toList)
        }

        def isSyntheticDefaultArgGetter(
            s: Symbol,
            tree: Tree,
            outer: Tree,
        ): Boolean = {
          if (s == Symbol.noSymbol) return false
          val dsym = dsymOf(s)
          val isDefaultKind =
            dsym != null && dsym.exists && (
              try
                dsym.name.is(dotty.tools.dotc.core.NameKinds.DefaultGetterName)
              catch { case _: Throwable => false }
            )
          val hasDefaultName =
            isDefaultKind ||
              s.name.contains("$default$") ||
              (dsym != null && dsym.exists && dsym.name.toString.contains(
                "$default$"
              ))
          if (!hasDefaultName) return false
          val sp = tpdOf(tree).span
          val explicitInSource =
            sp.exists && sp.start >= 0 && sp.end <= code.length && sp.start < sp.end &&
              code.substring(sp.start, sp.end).contains("$default$")
          !explicitInSource && (
            isDefaultKind ||
              s.flags.is(Flags.Synthetic) ||
              s.flags.is(Flags.Artifact) ||
              sp.isSynthetic ||
              tpdOf(outer).span.isSynthetic
          )
        }

        def unwrapQualSymbol(q: Term): Symbol =
          q match {
            case TypeApply(fun, _) => unwrapQualSymbol(fun)
            case _ => q.symbol
          }

        def isOrdinaryMethodDef(s: Symbol): Boolean =
          s != Symbol.noSymbol &&
            s.isDefDef &&
            !s.flags.is(Flags.FieldAccessor) &&
            !s.flags.is(Flags.CaseAccessor) &&
            !s.flags.is(Flags.ParamAccessor) &&
            !s.flags.is(Flags.Module)

        def markInsertedApplyQualifier(q: Term): Unit = {
          insertedApplyQualifiers.put(
            q.asInstanceOf[AnyRef],
            java.lang.Boolean.TRUE,
          )
          q match {
            case TypeApply(fun, _) => markInsertedApplyQualifier(fun)
            case _ => ()
          }
        }

        val traverser = new TreeTraverser {
          override def traverseTree(tree: Tree)(owner: Symbol): Unit = {
            if (batchTimedOut || docState.timedOut || docState.boundExceeded)
              return
            docState.visited += 1
            if (docState.visited > MaxVisitedNodes) {
              docState.boundExceeded = true
              return
            }
            if (
              (docState.visited & 1023) == 0 &&
              (Thread.currentThread().isInterrupted || System
                .nanoTime() > deadlineNanos)
            ) {
              batchTimedOut = true
              docState.timedOut = true
              return
            }
            if (isHandled(tree)) return

            tree match {
              case inl @ Inlined(callOpt, bindings, expansion) =>
                callOpt match {
                  case Some(callTree) =>
                    val exprSpan = spanOf(inl).orElse(spanOf(callTree))
                    val tokSpan = calleeTokenSpan(callTree).orElse(exprSpan)
                    val callSym = callTree.symbol
                    val isMac =
                      callSym != Symbol.noSymbol && callSym.flags.is(
                        Flags.Macro
                      )
                    val st = if (isMac) "MACRO_EXPANDED" else "INLINE_EXPANDED"
                    val rs =
                      if (isMac) "SCALA3_MACRO_EXPANSION"
                      else "SCALA3_INLINE_EXPANSION"
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        docState.inlineds += InlinedSpan(ts, te, es, ee, st, rs)
                        // Traverse argument expressions in bindings / callTree that lie strictly outside tokSpan.
                        bindings.foreach { b =>
                          spanOf(b).foreach { case (bs, be) =>
                            if (be <= ts || bs >= te) traverseTree(b)(owner)
                          }
                        }
                        traverseInlinedCallArgs(callTree, ts, te, owner)
                      case _ => ()
                    }
                  case None =>
                    // Position wrapper without an explicit call tree; traverse children normally.
                    bindings.foreach(traverseTree(_)(owner))
                    traverseTree(expansion)(owner)
                }

              case app: Apply =>
                val (fun, argLists) = unwrapApplyChain(app)
                fun match {
                  case sel @ Select(n @ New(tpt), _)
                      if sel.symbol != Symbol.noSymbol && sel.symbol.isClassConstructor =>
                    markHandled(sel)
                    markHandled(n)
                    val sym = sel.symbol
                    val tokSpan = spanOf(tpt).orElse(spanOf(n))
                    val exprSpan = spanOf(app).orElse(spanOf(sel))
                    val allocStart = spanOf(n)
                      .map(_._1)
                      .getOrElse(tokSpan.map(_._1).getOrElse(-1))
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        val matchStart =
                          if (allocStart >= 0) math.min(allocStart, ts) else ts
                        if (docState.hasRequestedOffsetIn(matchStart, te)) {
                          buildCallable(
                            sym,
                            qualOpt = None,
                            insertedApply = false,
                          ).foreach { c =>
                            docState.candidates += CallCandidate(
                              ts,
                              te,
                              es,
                              ee,
                              allocStart,
                              c,
                            )
                          }
                        }
                      case _ => ()
                    }
                    argLists.foreach(_.foreach(traverseTree(_)(owner)))

                  case sel @ Select(qual, _)
                      if sel.symbol != Symbol.noSymbol &&
                        (sel.symbol.isDefDef || sel.symbol.isClassConstructor) =>
                    markHandled(sel)
                    val sym = sel.symbol
                    val isApplyName = sel.name == "apply"
                    val explicitNameSpan = explicitSelectNameSpan(sel)
                    val insertedApply = isApplyName && explicitNameSpan.isEmpty
                    val qualIsOrdinaryDef =
                      insertedApply && isOrdinaryMethodDef(
                        unwrapQualSymbol(qual)
                      )
                    if (
                      !isSyntheticDefaultArgGetter(
                        sym,
                        sel,
                        app,
                      ) && !qualIsOrdinaryDef
                    ) {
                      val tokSpan =
                        if (insertedApply) qualifierTokenSpan(qual)
                        else explicitNameSpan.orElse(spanOf(sel))
                      val exprSpan = spanOf(app).orElse(spanOf(sel))
                      if (insertedApply) {
                        markInsertedApplyQualifier(qual)
                      }
                      (tokSpan, exprSpan) match {
                        case (Some((ts, te)), Some((es, ee))) =>
                          if (sym.flags.is(Flags.Macro)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "MACRO_EXPANDED",
                              "SCALA3_MACRO_CALL",
                            )
                          } else if (sym.flags.is(Flags.Inline)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "INLINE_EXPANDED",
                              "SCALA3_INLINE_CALL",
                            )
                          } else if (docState.hasRequestedOffsetIn(ts, te)) {
                            buildCallable(
                              sym,
                              qualOpt = Some(qual),
                              insertedApply = insertedApply,
                            ).foreach { c =>
                              docState.candidates += CallCandidate(
                                ts,
                                te,
                                es,
                                ee,
                                ts,
                                c,
                              )
                            }
                          }
                        case _ => ()
                      }
                    }
                    traverseTree(qual)(owner)
                    argLists.foreach(_.foreach(traverseTree(_)(owner)))

                  case id @ Ident(_)
                      if id.symbol != Symbol.noSymbol &&
                        (id.symbol.isDefDef || id.symbol.isClassConstructor) =>
                    markHandled(id)
                    val sym = id.symbol
                    if (!isSyntheticDefaultArgGetter(sym, id, app)) {
                      val tokSpan = spanOf(id)
                      val exprSpan = spanOf(app).orElse(tokSpan)
                      (tokSpan, exprSpan) match {
                        case (Some((ts, te)), Some((es, ee))) =>
                          if (sym.flags.is(Flags.Macro)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "MACRO_EXPANDED",
                              "SCALA3_MACRO_CALL",
                            )
                          } else if (sym.flags.is(Flags.Inline)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "INLINE_EXPANDED",
                              "SCALA3_INLINE_CALL",
                            )
                          } else if (docState.hasRequestedOffsetIn(ts, te)) {
                            buildCallable(
                              sym,
                              qualOpt = None,
                              insertedApply = false,
                            ).foreach { c =>
                              docState.candidates += CallCandidate(
                                ts,
                                te,
                                es,
                                ee,
                                ts,
                                c,
                              )
                            }
                          }
                        case _ => ()
                      }
                    }
                    argLists.foreach(_.foreach(traverseTree(_)(owner)))

                  case _ =>
                    super.traverseTree(tree)(owner)
                }

              case ta @ TypeApply(fun, _)
                  if !insertedApplyQualifiers.containsKey(
                    ta.asInstanceOf[AnyRef]
                  ) =>
                fun match {
                  case sel @ Select(qual, _)
                      if !insertedApplyQualifiers.containsKey(
                        sel.asInstanceOf[AnyRef]
                      ) &&
                        sel.symbol != Symbol.noSymbol &&
                        (sel.symbol.isDefDef || sel.symbol.isClassConstructor) =>
                    markHandled(sel)
                    val sym = sel.symbol
                    if (!isSyntheticDefaultArgGetter(sym, sel, ta)) {
                      val tokSpan =
                        explicitSelectNameSpan(sel).orElse(spanOf(sel))
                      val exprSpan = spanOf(ta).orElse(spanOf(sel))
                      (tokSpan, exprSpan) match {
                        case (Some((ts, te)), Some((es, ee))) =>
                          if (sym.flags.is(Flags.Macro)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "MACRO_EXPANDED",
                              "SCALA3_MACRO_CALL",
                            )
                          } else if (sym.flags.is(Flags.Inline)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "INLINE_EXPANDED",
                              "SCALA3_INLINE_CALL",
                            )
                          } else if (docState.hasRequestedOffsetIn(ts, te)) {
                            buildCallable(
                              sym,
                              qualOpt = Some(qual),
                              insertedApply = false,
                            ).foreach { c =>
                              docState.candidates += CallCandidate(
                                ts,
                                te,
                                es,
                                ee,
                                ts,
                                c,
                              )
                            }
                          }
                        case _ => ()
                      }
                    }
                    traverseTree(qual)(owner)

                  case id @ Ident(_)
                      if !insertedApplyQualifiers.containsKey(
                        id.asInstanceOf[AnyRef]
                      ) &&
                        id.symbol != Symbol.noSymbol &&
                        (id.symbol.isDefDef || id.symbol.isClassConstructor) =>
                    markHandled(id)
                    val sym = id.symbol
                    if (!isSyntheticDefaultArgGetter(sym, id, ta)) {
                      val tokSpan = spanOf(id)
                      val exprSpan = spanOf(ta).orElse(tokSpan)
                      (tokSpan, exprSpan) match {
                        case (Some((ts, te)), Some((es, ee))) =>
                          if (sym.flags.is(Flags.Macro)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "MACRO_EXPANDED",
                              "SCALA3_MACRO_CALL",
                            )
                          } else if (sym.flags.is(Flags.Inline)) {
                            docState.inlineds += InlinedSpan(
                              ts,
                              te,
                              es,
                              ee,
                              "INLINE_EXPANDED",
                              "SCALA3_INLINE_CALL",
                            )
                          } else if (docState.hasRequestedOffsetIn(ts, te)) {
                            buildCallable(
                              sym,
                              qualOpt = None,
                              insertedApply = false,
                            ).foreach { c =>
                              docState.candidates += CallCandidate(
                                ts,
                                te,
                                es,
                                ee,
                                ts,
                                c,
                              )
                            }
                          }
                        case _ => ()
                      }
                    }

                  case _ =>
                    super.traverseTree(tree)(owner)
                }

              case sel @ Select(qual, _)
                  if !insertedApplyQualifiers.containsKey(
                    sel.asInstanceOf[AnyRef]
                  ) &&
                    sel.symbol != Symbol.noSymbol &&
                    sel.symbol.isDefDef && !sel.symbol.isClassConstructor =>
                val sym = sel.symbol
                if (!isSyntheticDefaultArgGetter(sym, sel, sel)) {
                  val tokSpan = explicitSelectNameSpan(sel)
                  val exprSpan = spanOf(sel)
                  (tokSpan, exprSpan) match {
                    case (Some((ts, te)), Some((es, ee))) =>
                      if (sym.flags.is(Flags.Macro)) {
                        docState.inlineds += InlinedSpan(
                          ts,
                          te,
                          es,
                          ee,
                          "MACRO_EXPANDED",
                          "SCALA3_MACRO_CALL",
                        )
                      } else if (sym.flags.is(Flags.Inline)) {
                        docState.inlineds += InlinedSpan(
                          ts,
                          te,
                          es,
                          ee,
                          "INLINE_EXPANDED",
                          "SCALA3_INLINE_CALL",
                        )
                      } else if (docState.hasRequestedOffsetIn(ts, te)) {
                        buildCallable(
                          sym,
                          qualOpt = Some(qual),
                          insertedApply = false,
                        ).foreach { c =>
                          docState.candidates += CallCandidate(
                            ts,
                            te,
                            es,
                            ee,
                            ts,
                            c,
                          )
                        }
                      }
                    case _ => ()
                  }
                }
                traverseTree(qual)(owner)

              case id @ Ident(_)
                  if !insertedApplyQualifiers.containsKey(
                    id.asInstanceOf[AnyRef]
                  ) &&
                    id.symbol != Symbol.noSymbol &&
                    id.symbol.isDefDef && !id.symbol.isClassConstructor =>
                val sym = id.symbol
                if (!isSyntheticDefaultArgGetter(sym, id, id)) {
                  spanOf(id).foreach { case (ts, te) =>
                    if (sym.flags.is(Flags.Macro)) {
                      docState.inlineds += InlinedSpan(
                        ts,
                        te,
                        ts,
                        te,
                        "MACRO_EXPANDED",
                        "SCALA3_MACRO_CALL",
                      )
                    } else if (sym.flags.is(Flags.Inline)) {
                      docState.inlineds += InlinedSpan(
                        ts,
                        te,
                        ts,
                        te,
                        "INLINE_EXPANDED",
                        "SCALA3_INLINE_CALL",
                      )
                    } else if (docState.hasRequestedOffsetIn(ts, te)) {
                      buildCallable(sym, qualOpt = None, insertedApply = false)
                        .foreach { c =>
                          docState.candidates += CallCandidate(
                            ts,
                            te,
                            ts,
                            te,
                            ts,
                            c,
                          )
                        }
                    }
                  }
                }

              case _ =>
                super.traverseTree(tree)(owner)
            }
          }

          private def traverseInlinedCallArgs(
              callTree: Tree,
              tokStart: Int,
              tokEnd: Int,
              owner: Symbol,
          ): Unit =
            callTree match {
              case Apply(fun, args) =>
                traverseInlinedCallArgs(fun, tokStart, tokEnd, owner)
                args.foreach { arg =>
                  spanOf(arg).foreach { case (s, e) =>
                    if (e <= tokStart || s >= tokEnd) traverseTree(arg)(owner)
                  }
                }
              case TypeApply(fun, _) =>
                traverseInlinedCallArgs(fun, tokStart, tokEnd, owner)
              case Select(qual, _) =>
                spanOf(qual).foreach { case (s, e) =>
                  if (e <= tokStart || s >= tokEnd) traverseTree(qual)(owner)
                }
              case _ => ()
            }
        }

        traverser.traverseTree(rootTree.asInstanceOf[Tree])(Symbol.noSymbol)
      }
    }

    val reporter = new StoreReporter(null, false)
    var batchException: Option[Throwable] = None

    if (batchTastyFiles.nonEmpty) {
      if (
        Thread.currentThread().isInterrupted || System
          .nanoTime() > deadlineNanos
      ) {
        batchTimedOut = true
      } else {
        val driver = new Driver {
          override protected def newCompiler(using Context): Compiler =
            new TASTYCompiler {
              override def phases: List[List[Phase]] =
                List(List(trackingReadTasty), List(inspectionPhase))
            }
        }

        val cpEntries = (outputRoot :: classpath)
          .filter(e => e != null && e.nonEmpty)
          .distinct
        val args = Array(
          "-from-tasty",
          "-classpath",
          cpEntries.mkString(File.pathSeparator),
        ) ++ batchTastyFiles.toArray
        try {
          driver.process(args, reporter, null)
        } catch {
          case NonFatal(t) =>
            batchException = Some(t)
        }
      }
    }

    // Per-document error isolation: in a multi-doc batch, a single corrupt/unreadable
    // .tasty file must never poison healthy sibling documents.
    val needsFullIsolation =
      allowSingleDocFallback && docs.size > 1 && !batchTimedOut &&
        (batchException.nonEmpty || reporter.hasErrors || unmappedUnits > 0)

    def outcomeFromState(
        st: DocState,
        expectedUnits: Int,
        errFlag: Boolean,
        excOpt: Option[Throwable],
    ): DocOutcome = {
      val codeLen = st.doc.sourceText.length
      if (st.colliding) {
        DocOutcome(
          st.doc.uri,
          "AMBIGUOUS_TREE",
          Some("DUPLICATE_TASTY_FILE_IN_BATCH"),
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      } else if (
        st.timedOut ||
        (batchTimedOut && (st.unitsInspected < expectedUnits || st.emptyTreeUnits > 0 || unmappedUnits > 0))
      ) {
        DocOutcome(
          st.doc.uri,
          "TIMEOUT",
          Some("TASTY_INSPECTION_TIMEOUT"),
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      } else if (st.boundExceeded) {
        DocOutcome(
          st.doc.uri,
          "UNAVAILABLE",
          Some("DOCUMENT_FACT_BOUND"),
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      } else if (st.staleProduct) {
        DocOutcome(
          st.doc.uri,
          "AMBIGUOUS_TREE",
          Some("STALE_TASTY_SPAN"),
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      } else if (excOpt.nonEmpty) {
        val t = excOpt.get
        DocOutcome(
          st.doc.uri,
          "UNAVAILABLE",
          Some(
            s"BRIDGE_EXCEPTION:${t.getClass.getSimpleName}:${Option(t.getMessage).getOrElse("")}"
          ),
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      } else if (st.emptyTreeUnits > 0) {
        DocOutcome(
          st.doc.uri,
          "UNAVAILABLE",
          Some("TASTY_EMPTY_TREE"),
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      } else if (st.unitsInspected == 0 || errFlag) {
        val msg = if (errFlag) "TASTY_READ_ERROR" else "NO_TASTY_UNITS_LOADED"
        DocOutcome(
          st.doc.uri,
          "UNAVAILABLE",
          Some(msg),
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      } else {
        DocOutcome(
          st.doc.uri,
          "AVAILABLE",
          None,
          st.doc.positions,
          st.lineStarts,
          codeLen,
          st.candidates,
          st.inlineds,
        )
      }
    }

    val outcomes = new Array[DocOutcome](docs.size)
    var i = 0
    while (i < docs.size) {
      val st = docStates(i)
      val expectedUnits = dedupedTastyByDoc(i).size
      val hasTasty = expectedUnits > 0
      if (st.colliding || !hasTasty) {
        outcomes(i) = outcomeFromState(
          st,
          expectedUnits = expectedUnits,
          errFlag = false,
          excOpt = None,
        )
      } else if (needsFullIsolation) {
        outcomes(i) = runSingleDocOutcome(
          doc = docs(i),
          platform = platform,
          classpath = classpath,
          outputRoot = outputRoot,
          workspaceRoot = workspaceRoot,
          deadlineNanos = deadlineNanos,
          zipCache = zipCache,
          workspaceClassDirs = workspaceClassDirs,
        )
      } else if (
        allowSingleDocFallback && docs.size > 1 && !batchTimedOut &&
        !st.timedOut && !st.boundExceeded && !st.staleProduct &&
        (st.unitsInspected < expectedUnits || st.emptyTreeUnits > 0)
      ) {
        outcomes(i) = runSingleDocOutcome(
          doc = docs(i),
          platform = platform,
          classpath = classpath,
          outputRoot = outputRoot,
          workspaceRoot = workspaceRoot,
          deadlineNanos = deadlineNanos,
          zipCache = zipCache,
          workspaceClassDirs = workspaceClassDirs,
        )
      } else {
        outcomes(i) = outcomeFromState(
          st,
          expectedUnits = expectedUnits,
          errFlag = reporter.hasErrors,
          excOpt = batchException,
        )
      }
      i += 1
    }
    outcomes.toIndexedSeq
  }

  private def safeAssociatedFile(
      sym: Symbols.Symbol
  )(using Context): Option[AbstractFile] =
    if (sym == null || !sym.exists) None
    else
      try {
        val af = sym.associatedFile
        if (
          af != null && af != NoAbstractFile && af.path != null && af.path.nonEmpty
        ) Some(af)
        else None
      } catch {
        case _: Throwable => None
      }

  private def classifyAbstractFile(
      af: AbstractFile,
      workspaceClassDirs: List[String],
      workspaceRoot: String,
      platform: String,
  ): (String, Option[String], Option[String], Option[String]) = {
    val rawPath = af.path.replace('\\', '/')
    extractJdkModuleEntry(rawPath) match {
      case Some((mod, entry)) =>
        return ("BOOTCLASSPATH_OR_JDK", None, Some(entry), Some(mod))
      case None => ()
    }

    val nioUriOpt =
      try Option(af.jpath).map(_.toUri.toString)
      catch { case _: Throwable => None }
    nioUriOpt match {
      case Some(uri) =>
        extractJdkModuleEntry(uri) match {
          case Some((mod, entry)) =>
            return ("BOOTCLASSPATH_OR_JDK", None, Some(entry), Some(mod))
          case None => ()
        }
        extractCtSymUriModuleEntry(uri) match {
          case Some((mod, entry)) =>
            return ("BOOTCLASSPATH_OR_JDK", None, Some(entry), Some(mod))
          case None => ()
        }
      case None => ()
    }

    af.underlyingSource match {
      case Some(src) if src.path != null && src.path.endsWith(".jar") =>
        val container =
          Option(src.file)
            .map(_.getAbsolutePath)
            .getOrElse(src.path)
            .replace('\\', '/')
        val entry = extractJarEntryPath(rawPath, container)
        val kind =
          if (isBootclasspathJar(container)) "BOOTCLASSPATH_OR_JDK"
          else if (platform == "js" && entry.endsWith(".sjsir")) "SCALAJS_IR"
          else "DEPENDENCY_JAR"
        return (kind, Some(container), Some(entry), None)
      case _ => ()
    }

    val jarParenIdx = rawPath.indexOf(".jar(")
    if (jarParenIdx > 0 && rawPath.endsWith(")")) {
      val container = rawPath.substring(0, jarParenIdx + 4)
      val entry =
        rawPath.substring(jarParenIdx + 5, rawPath.length - 1).stripPrefix("/")
      val kind =
        if (isBootclasspathJar(container)) "BOOTCLASSPATH_OR_JDK"
        else if (platform == "js" && entry.endsWith(".sjsir")) "SCALAJS_IR"
        else "DEPENDENCY_JAR"
      return (kind, Some(container), Some(entry), None)
    }

    val jarBangIdx = rawPath.indexOf(".jar!/")
    if (jarBangIdx > 0) {
      val container =
        rawPath
          .substring(0, jarBangIdx + 4)
          .stripPrefix("jar:file:")
          .stripPrefix("file:")
      val entry = rawPath.substring(jarBangIdx + 6).stripPrefix("/")
      val kind =
        if (isBootclasspathJar(container)) "BOOTCLASSPATH_OR_JDK"
        else if (platform == "js" && entry.endsWith(".sjsir")) "SCALAJS_IR"
        else "DEPENDENCY_JAR"
      return (kind, Some(container), Some(entry), None)
    }

    val absPath =
      Option(af.file)
        .map(_.getAbsolutePath.replace('\\', '/'))
        .getOrElse(rawPath)
    val normWs = workspaceRoot.replace('\\', '/').stripSuffix("/")
    if (absPath.endsWith(".scala") || absPath.endsWith(".java")) {
      val rel =
        if (normWs.nonEmpty && absPath.startsWith(normWs + "/"))
          absPath.substring(normWs.length + 1)
        else absPath
      ("WORKSPACE_FILE", None, Some(rel), None)
    } else if (absPath.endsWith(".class") || absPath.endsWith(".tasty")) {
      workspaceClassDirs.find(dir =>
        dir.nonEmpty && absPath.startsWith(dir + "/")
      ) match {
        case Some(dir) =>
          (
            "WORKSPACE_CLASS_DIR",
            Some(dir),
            Some(absPath.substring(dir.length + 1)),
            None,
          )
        case None =>
          ("WORKSPACE_CLASS_DIR", None, Some(absPath), None)
      }
    } else if (absPath.endsWith(".sjsir")) {
      ("SCALAJS_IR", None, Some(absPath), None)
    } else {
      ("UNKNOWN", None, Some(absPath), None)
    }
  }

  private def extractCtSymUriModuleEntry(
      uri: String
  ): Option[(String, String)] = {
    val bangIdx = uri.indexOf("!/")
    if (!uri.startsWith("jar:file:") || bangIdx <= 0) return None
    val container = uri.substring(0, bangIdx).replace('\\', '/')
    if (!container.endsWith("/lib/ct.sym")) return None
    val normalized =
      uri.substring(bangIdx + 2).replace('\\', '/').stripPrefix("/")
    if (!normalized.endsWith(".sig") || normalized.contains("..")) return None
    val firstSlash = normalized.indexOf('/')
    if (firstSlash <= 0) return None
    val releaseCodes = normalized.substring(0, firstSlash)
    if (
      releaseCodes.isEmpty ||
      !releaseCodes
        .forall(ch => (ch >= '0' && ch <= '9') || (ch >= 'A' && ch <= 'Z'))
    ) return None
    val afterRelease = normalized.substring(firstSlash + 1)
    val secondSlash = afterRelease.indexOf('/')
    if (secondSlash <= 0 || secondSlash + 1 >= afterRelease.length) return None
    val jdkModule = afterRelease.substring(0, secondSlash)
    if (
      !jdkModule.contains('.') ||
      !jdkModule.forall(ch => ch.isLetterOrDigit || ch == '.' || ch == '_')
    ) return None
    val sigEntry = afterRelease.substring(secondSlash + 1)
    if (sigEntry.length <= 4) return None
    Some((jdkModule, sigEntry.stripSuffix(".sig") + ".class"))
  }

  private def extractJdkModuleEntry(path: String): Option[(String, String)] = {
    val normalized =
      if (path.startsWith("jrt:/modules/")) path.stripPrefix("jrt:/modules/")
      else if (path.startsWith("jrt:/")) path.stripPrefix("jrt:/")
      else if (path.startsWith("/modules/")) path.stripPrefix("/modules/")
      else return None
    val slash = normalized.indexOf('/')
    if (slash > 0 && slash + 1 < normalized.length)
      Some((normalized.substring(0, slash), normalized.substring(slash + 1)))
    else None
  }

  private def extractJarEntryPath(
      rawPath: String,
      container: String,
  ): String = {
    val jarParenIdx = rawPath.indexOf(".jar(")
    if (jarParenIdx > 0 && rawPath.endsWith(")")) {
      rawPath.substring(jarParenIdx + 5, rawPath.length - 1).stripPrefix("/")
    } else if (rawPath.startsWith(container)) {
      rawPath
        .stripPrefix(container)
        .stripPrefix("!")
        .stripPrefix("/")
        .stripPrefix("(")
        .stripSuffix(")")
    } else {
      rawPath.stripPrefix("/")
    }
  }

  private def isBootclasspathJar(container: String): Boolean =
    container.endsWith("/rt.jar") || container.endsWith("/jrt-fs.jar") ||
      container.endsWith("/classes.jar")

  private def metaInfVersionPrefix(entry: String): Option[String] = {
    val prefix = "META-INF/versions/"
    if (!entry.startsWith(prefix)) None
    else {
      val slash = entry.indexOf('/', prefix.length)
      if (slash > prefix.length) {
        val ver = entry.substring(prefix.length, slash)
        if (ver.nonEmpty && ver.forall(_.isDigit))
          Some(entry.substring(0, slash + 1))
        else None
      } else None
    }
  }

  private def dirEntryExists(dirPath: String, entryPath: String): Boolean =
    try new File(dirPath, entryPath).isFile
    catch { case _: Throwable => false }

  private def normalizeJvmTastyOriginEntry(
      platform: String,
      originKind: String,
      containerOpt: Option[String],
      entryOpt: Option[String],
      binaryOwner: Option[String],
      jarHasEntry: (String, String) => Boolean,
  ): Option[String] = {
    if (platform != "jvm") return entryOpt
    if (originKind != "DEPENDENCY_JAR" && originKind != "WORKSPACE_CLASS_DIR")
      return entryOpt
    (binaryOwner, entryOpt) match {
      case (Some(bin), Some(entry))
          if bin.nonEmpty && entry.endsWith(".tasty") =>
        val baseClassEntry = s"$bin.class"
        if (originKind == "DEPENDENCY_JAR") {
          (metaInfVersionPrefix(entry), containerOpt) match {
            case (Some(mrPrefix), Some(jarPath)) =>
              val versioned = s"$mrPrefix$baseClassEntry"
              if (jarHasEntry(jarPath, versioned)) Some(versioned)
              else Some(baseClassEntry)
            case _ =>
              Some(baseClassEntry)
          }
        } else {
          Some(baseClassEntry)
        }
      case (Some(bin), Some(entry))
          if bin.nonEmpty && entry.endsWith(".class") =>
        val baseClassEntry = s"$bin.class"
        val mrPrefixOpt = metaInfVersionPrefix(entry)
        val alreadyMatches =
          entry == baseClassEntry || mrPrefixOpt.exists(p =>
            entry == s"$p$baseClassEntry"
          )
        if (alreadyMatches) entryOpt
        else if (originKind == "DEPENDENCY_JAR") {
          containerOpt match {
            case Some(jarPath) =>
              val versionedOpt = mrPrefixOpt.map(p => s"$p$baseClassEntry")
              if (versionedOpt.exists(v => jarHasEntry(jarPath, v)))
                versionedOpt
              else if (jarHasEntry(jarPath, baseClassEntry))
                Some(baseClassEntry)
              else entryOpt
            case None =>
              entryOpt
          }
        } else {
          containerOpt match {
            case Some(dirPath) if dirEntryExists(dirPath, baseClassEntry) =>
              Some(baseClassEntry)
            case _ =>
              entryOpt
          }
        }
      case _ =>
        entryOpt
    }
  }

  private def lspPositionToOffset(
      pos: LspPos,
      lineStarts: Array[Int],
      codeLength: Int,
  ): Option[Int] = {
    if (pos.line < 0 || pos.character < 0 || pos.line >= lineStarts.length) None
    else {
      val lineStart = lineStarts(pos.line)
      val lineEnd =
        if (pos.line + 1 < lineStarts.length) lineStarts(pos.line + 1) - 1
        else codeLength
      val offset = lineStart + pos.character
      if (offset < lineStart || offset > lineEnd) None else Some(offset)
    }
  }

  private def offsetToLspPos(
      offset: Int,
      lineStarts: Array[Int],
      codeLength: Int,
  ): LspPos = {
    val clamped = math.max(0, math.min(offset, codeLength))
    val found = java.util.Arrays.binarySearch(lineStarts, clamped)
    val line = if (found >= 0) found else -found - 2
    LspPos(line, clamped - lineStarts(line))
  }

  private def renderSingleOutcomeJson(out: DocOutcome): String =
    if (out.status != "AVAILABLE") {
      errorResponseJson(
        out.status,
        out.reason.getOrElse("TASTY_INSPECTION_FAILED"),
      )
    } else {
      renderResultsJson(
        out.positions,
        out.lineStarts,
        out.codeLength,
        out.candidates,
        out.inlineds,
      )
    }

  private def renderBatchResponseJson(
      status: String,
      reason: Option[String],
      outcomes: IndexedSeq[DocOutcome],
  ): String = {
    val sb = new java.lang.StringBuilder()
    sb.append("{\"status\":"); writeStr(sb, status)
    sb.append(",\"reason\":"); writeOptStr(sb, reason)
    sb.append(",\"documents\":[")
    var firstDoc = true
    var i = 0
    while (i < outcomes.length) {
      if (!firstDoc) sb.append(',')
      firstDoc = false
      appendBatchDocOutcome(sb, outcomes(i))
      i += 1
    }
    sb.append("]}")
    sb.toString
  }

  private def appendBatchDocOutcome(
      sb: java.lang.StringBuilder,
      out: DocOutcome,
  ): Unit = {
    sb.append("{\"uri\":"); writeStr(sb, out.uri)
    sb.append(",\"status\":"); writeStr(sb, out.status)
    sb.append(",\"reason\":"); writeOptStr(sb, out.reason)
    sb.append(",\"results\":[")
    if (out.status == "AVAILABLE") {
      var first = true
      out.positions.foreach { reqPos =>
        if (!first) sb.append(',')
        first = false
        appendPositionResult(
          sb,
          reqPos,
          out.lineStarts,
          out.codeLength,
          out.candidates,
          out.inlineds,
        )
      }
    }
    sb.append("]}")
  }

  private def renderResultsJson(
      positions: List[LspPos],
      lineStarts: Array[Int],
      codeLength: Int,
      candidates: mutable.ArrayBuffer[CallCandidate],
      inlineds: mutable.ArrayBuffer[InlinedSpan],
  ): String = {
    val sb = new java.lang.StringBuilder()
    sb.append("{\"status\":\"AVAILABLE\",\"reason\":null,\"results\":[")
    var first = true
    positions.foreach { reqPos =>
      if (!first) sb.append(',')
      first = false
      appendPositionResult(
        sb,
        reqPos,
        lineStarts,
        codeLength,
        candidates,
        inlineds,
      )
    }
    sb.append("]}")
    sb.toString
  }

  private def appendPositionResult(
      sb: java.lang.StringBuilder,
      reqPos: LspPos,
      lineStarts: Array[Int],
      codeLength: Int,
      candidates: mutable.ArrayBuffer[CallCandidate],
      inlineds: mutable.ArrayBuffer[InlinedSpan],
  ): Unit = {
    lspPositionToOffset(reqPos, lineStarts, codeLength) match {
      case None =>
        writePosResult(
          sb,
          reqPos,
          "UNAVAILABLE",
          Some("POSITION_OUT_OF_RANGE"),
          None,
          None,
          None,
          lineStarts,
          codeLength,
        )
      case Some(offset) =>
        val tokInl =
          inlineds.filter(m => offset >= m.tokenStart && offset < m.tokenEnd)
        if (tokInl.nonEmpty) {
          val best = tokInl.minBy(m =>
            (m.tokenEnd - m.tokenStart, m.exprEnd - m.exprStart)
          )
          writePosResult(
            sb,
            reqPos,
            best.status,
            Some(best.reason),
            Some((best.tokenStart, best.tokenEnd)),
            Some((best.exprStart, best.exprEnd)),
            None,
            lineStarts,
            codeLength,
          )
        } else {
          val matches = candidates.filter(c =>
            (offset >= c.tokenStart && offset < c.tokenEnd) ||
              (c.allocStart >= 0 && offset >= c.allocStart && offset < c.tokenEnd)
          )
          if (matches.nonEmpty) {
            val minWidth = matches.map(c => c.tokenEnd - c.tokenStart).min
            val narrowest =
              matches.filter(c => (c.tokenEnd - c.tokenStart) == minWidth)
            val deduped = mutable.LinkedHashMap.empty[String, CallCandidate]
            narrowest.foreach { c =>
              val key = c.callable.semanticdbSymbol
              if (key.nonEmpty && !deduped.contains(key)) deduped.put(key, c)
            }
            if (deduped.isEmpty) {
              writePosResult(
                sb,
                reqPos,
                "UNAVAILABLE",
                Some("SYMBOL_UNAVAILABLE"),
                Some((narrowest.head.tokenStart, narrowest.head.tokenEnd)),
                Some((narrowest.head.exprStart, narrowest.head.exprEnd)),
                None,
                lineStarts,
                codeLength,
              )
            } else if (deduped.size > 1) {
              val first = deduped.values.head
              writePosResult(
                sb,
                reqPos,
                "AMBIGUOUS",
                Some("MULTIPLE_SELECTED_CALLABLES"),
                Some((first.tokenStart, first.tokenEnd)),
                Some((first.exprStart, first.exprEnd)),
                None,
                lineStarts,
                codeLength,
              )
            } else {
              val chosen = deduped.values.head
              writePosResult(
                sb,
                reqPos,
                "AVAILABLE",
                None,
                Some((chosen.tokenStart, chosen.tokenEnd)),
                Some((chosen.exprStart, chosen.exprEnd)),
                Some(chosen.callable),
                lineStarts,
                codeLength,
              )
            }
          } else {
            val encInl =
              inlineds.filter(m => offset >= m.exprStart && offset < m.exprEnd)
            if (encInl.nonEmpty) {
              val best = encInl.minBy(m => m.exprEnd - m.exprStart)
              writePosResult(
                sb,
                reqPos,
                best.status,
                Some(best.reason),
                Some((best.tokenStart, best.tokenEnd)),
                Some((best.exprStart, best.exprEnd)),
                None,
                lineStarts,
                codeLength,
              )
            } else {
              writePosResult(
                sb,
                reqPos,
                "UNAVAILABLE",
                Some("NO_CALLSITE_AT_POSITION"),
                None,
                None,
                None,
                lineStarts,
                codeLength,
              )
            }
          }
        }
    }
  }

  private def writePosResult(
      sb: java.lang.StringBuilder,
      reqPos: LspPos,
      status: String,
      reason: Option[String],
      tokenRange: Option[(Int, Int)],
      exprRange: Option[(Int, Int)],
      callable: Option[SelectedCallableData],
      lineStarts: Array[Int],
      codeLength: Int,
  ): Unit = {
    sb.append("{\"requestPosition\":")
    writePos(sb, reqPos)
    sb.append(",\"status\":")
    writeStr(sb, status)
    sb.append(",\"reason\":")
    writeOptStr(sb, reason)
    sb.append(",\"tokenRange\":")
    tokenRange match {
      case Some((s, e)) =>
        writeRange(
          sb,
          offsetToLspPos(s, lineStarts, codeLength),
          offsetToLspPos(e, lineStarts, codeLength),
        )
      case None => sb.append("null")
    }
    sb.append(",\"expressionRange\":")
    exprRange match {
      case Some((s, e)) =>
        writeRange(
          sb,
          offsetToLspPos(s, lineStarts, codeLength),
          offsetToLspPos(e, lineStarts, codeLength),
        )
      case None => sb.append("null")
    }
    sb.append(",\"selectedCallable\":")
    callable match {
      case Some(c) => writeCallable(sb, c)
      case None => sb.append("null")
    }
    sb.append('}')
  }

  private def writeCallable(
      sb: java.lang.StringBuilder,
      c: SelectedCallableData,
  ): Unit = {
    sb.append("{\"semanticdbSymbol\":"); writeStr(sb, c.semanticdbSymbol)
    sb.append(",\"ownerSymbol\":"); writeStr(sb, c.ownerSymbol)
    sb.append(",\"binaryOwner\":"); writeOptStr(sb, c.binaryOwner)
    sb.append(",\"memberName\":"); writeStr(sb, c.memberName)
    sb.append(",\"erasedJvmDescriptor\":");
    writeOptStr(sb, c.erasedJvmDescriptor)
    sb.append(",\"isConstructor\":"); sb.append(c.isConstructor)
    sb.append(",\"isSyntheticApply\":"); sb.append(c.isSyntheticApply)
    sb.append(",\"isAbstract\":"); sb.append(c.isAbstract)
    sb.append(",\"isFinal\":"); sb.append(c.isFinal)
    sb.append(",\"isStatic\":"); sb.append(c.isStatic)
    sb.append(",\"isPrivate\":"); sb.append(c.isPrivate)
    sb.append(",\"isPrivateThis\":"); sb.append(c.isPrivateThis)
    sb.append(",\"isDefaultMethod\":"); sb.append(c.isDefaultMethod)
    sb.append(",\"isNative\":"); sb.append(c.isNative)
    sb.append(",\"isSynthetic\":"); sb.append(c.isSynthetic)
    sb.append(",\"isMacro\":"); sb.append(c.isMacro)
    sb.append(",\"isInline\":"); sb.append(c.isInline)
    sb.append(",\"isTransparent\":"); sb.append(c.isTransparent)
    sb.append(",\"isOwnerInterface\":"); sb.append(c.isOwnerInterface)
    sb.append(",\"isOwnerFinal\":"); sb.append(c.isOwnerFinal)
    sb.append(",\"isOwnerObject\":"); sb.append(c.isOwnerObject)
    sb.append(",\"isJavaDefined\":"); sb.append(c.isJavaDefined)
    sb.append(",\"origin\":{\"kind\":"); writeStr(sb, c.originKind)
    sb.append(",\"containerPath\":"); writeOptStr(sb, c.originContainerPath)
    sb.append(",\"entryPath\":"); writeOptStr(sb, c.originEntryPath)
    sb.append(",\"jdkModule\":"); writeOptStr(sb, c.originJdkModule)
    sb.append("},\"receiver\":")
    c.receiver match {
      case None => sb.append("null")
      case Some(r) =>
        sb.append("{\"ownerSymbol\":"); writeStr(sb, r.ownerSymbol)
        sb.append(",\"binaryOwner\":"); writeOptStr(sb, r.binaryOwner)
        sb.append(",\"relationshipKind\":"); writeStr(sb, r.relationshipKind)
        sb.append(",\"supertypeChain\":[")
        var f = true
        r.supertypeChain.foreach { s =>
          if (!f) sb.append(',')
          f = false
          writeStr(sb, s)
        }
        sb.append("]}")
    }
    sb.append('}')
  }

  private def writePos(sb: java.lang.StringBuilder, p: LspPos): Unit =
    sb.append("{\"line\":")
      .append(p.line)
      .append(",\"character\":")
      .append(p.character)
      .append('}')

  private def writeRange(
      sb: java.lang.StringBuilder,
      s: LspPos,
      e: LspPos,
  ): Unit = {
    sb.append("{\"start\":"); writePos(sb, s); sb.append(",\"end\":");
    writePos(sb, e); sb.append('}')
  }

  private def writeOptStr(
      sb: java.lang.StringBuilder,
      opt: Option[String],
  ): Unit =
    opt match {
      case Some(s) if s != null => writeStr(sb, s)
      case _ => sb.append("null")
    }

  private def writeStr(sb: java.lang.StringBuilder, s: String): Unit = {
    sb.append('"')
    var i = 0
    while (i < s.length) {
      val ch = s.charAt(i)
      ch match {
        case '"' => sb.append("\\\"")
        case '\\' => sb.append("\\\\")
        case '\b' => sb.append("\\b")
        case '\f' => sb.append("\\f")
        case '\n' => sb.append("\\n")
        case '\r' => sb.append("\\r")
        case '\t' => sb.append("\\t")
        case c if c < 0x20 =>
          sb.append("\\u")
          val hex = Integer.toHexString(c.toInt)
          var pad = 4 - hex.length
          while (pad > 0) { sb.append('0'); pad -= 1 }
          sb.append(hex)
        case c => sb.append(c)
      }
      i += 1
    }
    sb.append('"')
  }

  private def errorResponseJson(status: String, reason: String): String = {
    val sb = new java.lang.StringBuilder()
    sb.append("{\"status\":"); writeStr(sb, status)
    sb.append(",\"reason\":"); writeStr(sb, reason)
    sb.append(",\"results\":[]}")
    sb.toString
  }

  // Minimal zero-dependency JSON parser for the bridge request envelope.
  private final class MiniJson(src: String) {
    private var idx = 0

    private def skipWs(): Unit =
      while (idx < src.length && src.charAt(idx) <= ' ') idx += 1

    def parseValue(): Any = {
      skipWs()
      if (idx >= src.length)
        throw new IllegalArgumentException("Unexpected EOF")
      src.charAt(idx) match {
        case '{' => parseObj()
        case '[' => parseArr()
        case '"' => parseStr()
        case 't' => idx += 4; true
        case 'f' => idx += 5; false
        case 'n' => idx += 4; null
        case _ => parseNum()
      }
    }

    private def parseObj(): Map[String, Any] = {
      idx += 1 // '{'
      val m = mutable.HashMap.empty[String, Any]
      skipWs()
      if (idx < src.length && src.charAt(idx) == '}') {
        idx += 1
        return m.toMap
      }
      var done = false
      while (!done) {
        skipWs()
        val k = parseStr()
        skipWs()
        if (src.charAt(idx) != ':')
          throw new IllegalArgumentException("Expected ':'")
        idx += 1
        val v = parseValue()
        m.put(k, v)
        skipWs()
        src.charAt(idx) match {
          case ',' => idx += 1
          case '}' => idx += 1; done = true
          case c =>
            throw new IllegalArgumentException(
              s"Unexpected char '$c' in object"
            )
        }
      }
      m.toMap
    }

    private def parseArr(): List[Any] = {
      idx += 1 // '['
      val buf = mutable.ListBuffer.empty[Any]
      skipWs()
      if (idx < src.length && src.charAt(idx) == ']') {
        idx += 1
        return Nil
      }
      var done = false
      while (!done) {
        buf += parseValue()
        skipWs()
        src.charAt(idx) match {
          case ',' => idx += 1
          case ']' => idx += 1; done = true
          case c =>
            throw new IllegalArgumentException(s"Unexpected char '$c' in array")
        }
      }
      buf.toList
    }

    private def parseStr(): String = {
      if (src.charAt(idx) != '"')
        throw new IllegalArgumentException("Expected '\"'")
      idx += 1
      val sb = new java.lang.StringBuilder()
      while (idx < src.length) {
        val ch = src.charAt(idx)
        idx += 1
        if (ch == '"') return sb.toString
        if (ch == '\\') {
          val esc = src.charAt(idx)
          idx += 1
          esc match {
            case '"' => sb.append('"')
            case '\\' => sb.append('\\')
            case '/' => sb.append('/')
            case 'b' => sb.append('\b')
            case 'f' => sb.append('\f')
            case 'n' => sb.append('\n')
            case 'r' => sb.append('\r')
            case 't' => sb.append('\t')
            case 'u' =>
              val hex = src.substring(idx, idx + 4)
              idx += 4
              sb.append(Integer.parseInt(hex, 16).toChar)
            case other => sb.append(other)
          }
        } else {
          sb.append(ch)
        }
      }
      throw new IllegalArgumentException("Unterminated string")
    }

    private def parseNum(): Long = {
      val start = idx
      if (idx < src.length && src.charAt(idx) == '-') idx += 1
      while (
        idx < src.length && src.charAt(idx) >= '0' && src.charAt(idx) <= '9'
      ) idx += 1
      src.substring(start, idx).toLong
    }
  }

  private def parsePositions(raw: Any): List[LspPos] =
    Option(raw)
      .map(_.asInstanceOf[List[Any]])
      .getOrElse(Nil)
      .map { elem =>
        val m = elem.asInstanceOf[Map[String, Any]]
        LspPos(
          m("line").asInstanceOf[Long].toInt,
          m("character").asInstanceOf[Long].toInt,
        )
      }

  private def parseRequest(json: String): Request = {
    val obj = new MiniJson(json).parseValue().asInstanceOf[Map[String, Any]]
    def str(k: String): String =
      Option(obj.getOrElse(k, null)).map(_.toString).getOrElse("")
    def strList(k: String): List[String] =
      Option(obj.getOrElse(k, null))
        .map(_.asInstanceOf[List[Any]].map(_.toString))
        .getOrElse(Nil)
    val positions = parsePositions(obj.getOrElse("positions", Nil))
    val timeoutMs = obj
      .get("timeoutMs")
      .filter(_ != null)
      .map(_.asInstanceOf[Long])
      .getOrElse(30000L)
    Request(
      uri = str("uri"),
      sourceText = str("sourceText"),
      platform = str("platform"),
      classpath = strList("classpath"),
      outputRoot = str("outputRoot"),
      workspaceRoot = str("workspaceRoot"),
      tastyFiles = strList("tastyFiles"),
      positions = positions,
      timeoutMs = timeoutMs,
    )
  }

  private def parseBatchRequest(json: String): BatchRequest = {
    val obj = new MiniJson(json).parseValue().asInstanceOf[Map[String, Any]]
    def str(m: Map[String, Any], k: String): String =
      Option(m.getOrElse(k, null)).map(_.toString).getOrElse("")
    def strList(m: Map[String, Any], k: String): List[String] =
      Option(m.getOrElse(k, null))
        .map(_.asInstanceOf[List[Any]].map(_.toString))
        .getOrElse(Nil)
    val timeoutMs = obj
      .get("timeoutMs")
      .filter(_ != null)
      .map(_.asInstanceOf[Long])
      .getOrElse(30000L)
    val docs = Option(obj.getOrElse("documents", null))
      .map(_.asInstanceOf[List[Any]])
      .getOrElse(Nil)
      .map { elem =>
        val dm = elem.asInstanceOf[Map[String, Any]]
        BatchDoc(
          uri = str(dm, "uri"),
          sourceText = str(dm, "sourceText"),
          tastyFiles = strList(dm, "tastyFiles"),
          positions = parsePositions(dm.getOrElse("positions", Nil)),
        )
      }
    BatchRequest(
      platform = str(obj, "platform"),
      classpath = strList(obj, "classpath"),
      outputRoot = str(obj, "outputRoot"),
      workspaceRoot = str(obj, "workspaceRoot"),
      timeoutMs = timeoutMs,
      documents = docs,
    )
  }
}
