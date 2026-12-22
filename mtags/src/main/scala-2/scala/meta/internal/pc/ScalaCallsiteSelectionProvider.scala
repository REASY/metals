package scala.meta.internal.pc

import java.nio.charset.StandardCharsets
import java.util.IdentityHashMap
import java.util.{List => JList}

import scala.collection.mutable
import scala.reflect.internal.{Flags => gf}
import scala.reflect.io.AbstractFile

import scala.meta.internal.jdk.CollectionConverters._
import scala.meta.internal.mtags.MD5
import scala.meta.pc.VirtualFileParams

import com.google.gson.JsonArray
import com.google.gson.JsonNull
import com.google.gson.JsonObject
import org.eclipse.lsp4j.{Position => LspPosition}

/**
 * Demand-driven typed callsite selection evidence for Scala 2 targets.
 * Emits a bounded JSON document payload matching codehop.metals-callsite-selection.v1.
 */
final class ScalaCallsiteSelectionProvider(
    global: MetalsGlobal,
    params: VirtualFileParams,
    positions: JList[LspPosition]
) extends TypedCallsiteSelection[MetalsGlobal](global, params, positions) {
  import compiler.{addCompilationUnit, semanticdbDiagnosticsOf, typeCheck}

  override protected def symbolId(sym: compiler.Symbol): String =
    compiler.semanticdbSymbol(sym)

  def evidenceJson(): String = evidenceOrElse(_ => None)

  private[pc] def evidenceOrElse(
      onDiagnostics: compiler.Tree => Option[String]
  ): String = {
    params.checkCanceled()
    if (code.getBytes(StandardCharsets.UTF_8).length > MaxSourceBytes) {
      unavailableDocJson("UNAVAILABLE", "SOURCE_BOUND")
    } else {
      val unit = addCompilationUnit(code, uri, cursor = None, forceNew = false)
      typeCheck(unit)
      params.checkCanceled()
      val compilerCode = unit.source.content.mkString
      if (compilerCode != code && compilerCode != code + "\n") {
        unavailableDocJson("UNAVAILABLE", "SOURCE_CHANGED")
      } else if (
        semanticdbDiagnosticsOf(unit).exists(
          _.severity == scala.meta.internal.semanticdb.Diagnostic.Severity.ERROR
        )
      ) {
        onDiagnostics(unit.body).getOrElse(
          unavailableDocJson("DOCUMENT_DIAGNOSTICS", "COMPILER_ERROR")
        )
      } else {
        collectAndMatch(unit.body, None)
      }
    }
  }
}

private[pc] object TypedCallsiteSelection {
  val MaxVisitedNodes = 100000
}

/** Both compilers must apply the same position, macro and callable checks. */
private[pc] abstract class TypedCallsiteSelection[G <: scala.tools.nsc.Global](
    val compiler: G,
    params: VirtualFileParams,
    positions: JList[LspPosition]
) {
  protected def symbolId(sym: compiler.Symbol): String

  import compiler.{stringToTermName => _, stringToTypeName => _, _}

  protected final val MaxSourceBytes = 4 * 1024 * 1024
  protected def acceptsPosition(pos: Position): Boolean = true
  private val MaxSupertypeChain = 32

  protected final val code: String = params.text()
  private val md5 = MD5.compute(code)
  protected final val uri: String = params.uri().toString
  private lazy val lineStarts: Array[Int] = (Vector(0) ++ code.indices.collect {
    case i if code.charAt(i) == '\n' => i + 1
  }).toArray

  private final class MacroSpan(
      val tokenStart: Int,
      val tokenEnd: Int,
      val exprStart: Int,
      val exprEnd: Int,
      val reason: String
  )

  private final class CallCandidate(
      val tokenStart: Int,
      val tokenEnd: Int,
      val exprStart: Int,
      val exprEnd: Int,
      val allocStart: Int,
      val symbol: Symbol,
      val qualOpt: Option[Tree],
      val insertedApply: Boolean
  )

  // A single-buffer retry can miss a sibling source declaration. Publish
  // only PC selections corroborated by the clean batch tree, including the
  // full receiver, artifact, overload, invocation and callee token. Keep
  // the PC expression range. A focused batch Apply may end at the
  // selected name even when the PC retains the full argument list.
  private[pc] final def collectAndMatch(
      body: Tree,
      confirmation: Option[JsonArray]
  ): String = {
    matchRows(body) match {
      case None => unavailableDocJson("UNAVAILABLE", "DOCUMENT_FACT_BOUND")
      case Some(rows) =>
        confirmation.foreach { batch =>
          positions.asScala.indices.foreach { i =>
            val pcRow = rows.get(i).getAsJsonObject
            val other = batch.get(i).getAsJsonObject
            val selected = pcRow.get("selectedCallable")
            val witness = other.get("selectedCallable")
            if (
              selected != witness ||
              (!selected.isJsonNull && pcRow
                .get("tokenRange") != other.get("tokenRange"))
            ) {
              rows.set(
                i,
                positionResultJson(
                  positions.get(i),
                  "UNAVAILABLE",
                  Some("MACRO_ANNOTATION_SELECTION_MISMATCH"),
                  None,
                  None,
                  None
                )
              )
            }
          }
        }
        val root = new JsonObject()
        root.addProperty("uri", uri)
        root.addProperty("md5", md5)
        root.addProperty("status", "AVAILABLE")
        root.add("reason", JsonNull.INSTANCE)
        root.add("results", rows)
        root.toString
    }
  }

  protected final def matchRows(body: Tree): Option[JsonArray] = {
    val candidates = mutable.ArrayBuffer.empty[CallCandidate]
    val macros = mutable.ArrayBuffer.empty[MacroSpan]
    val handled = new IdentityHashMap[Tree, java.lang.Boolean]()
    val insertedApplyQualifiers = new IdentityHashMap[Tree, java.lang.Boolean]()
    var visited = 0
    var boundExceeded = false

    def markHandled(t: Tree): Unit = {
      handled.put(t, java.lang.Boolean.TRUE)
    }

    def isHandled(t: Tree): Boolean =
      handled.containsKey(t)

    def markInsertedApplyQualifier(q: Tree): Unit = {
      insertedApplyQualifiers.put(q, java.lang.Boolean.TRUE)
      q match {
        case TypeApply(fun, _) => markInsertedApplyQualifier(fun)
        case _ => ()
      }
    }

    object collect extends Traverser {
      override def traverse(tree: Tree): Unit = {
        params.checkCanceled()
        if (boundExceeded || tree == null || tree == EmptyTree) return
        visited += 1
        if (visited > TypedCallsiteSelection.MaxVisitedNodes) {
          boundExceeded = true
          return
        }

        // Check for whitebox/expanded macro attachment first.
        tree.attachments.get[analyzer.MacroExpansionAttachment] match {
          case Some(att) =>
            val expandee = att.expandee
            val exprSpan =
              spanOf(expandee.pos).orElse(spanOf(tree.pos))
            val tokSpan =
              calleeTokenSpanOf(expandee).orElse(exprSpan)
            (tokSpan, exprSpan) match {
              case (Some((ts, te)), Some((es, ee))) =>
                macros += new MacroSpan(
                  ts,
                  te,
                  es,
                  ee,
                  "SCALA2_MACRO_EXPANSION"
                )
                // Still visit explicit source arguments of expandee that lie outside tokSpan.
                traverseExpandeeArgs(expandee, ts, te)
              case _ => ()
            }
            return
          case None => ()
        }

        if (isHandled(tree)) {
          return
        }

        tree match {
          case app: Apply =>
            val (fun, argLists) = unwrapApplyChain(app)
            fun match {
              case sel @ Select(n @ New(tpt), _)
                  if sel.symbol != null && sel.symbol != NoSymbol && sel.symbol.isConstructor =>
                markHandled(sel)
                markHandled(n)
                val sym = sel.symbol
                val tokSpan = spanOf(tpt.pos).orElse(spanOf(n.pos))
                val exprSpan = visibleExprSpan(app, sel)
                val allocStart = spanOf(n.pos)
                  .map(_._1)
                  .getOrElse(tokSpan.map(_._1).getOrElse(-1))
                (tokSpan, exprSpan) match {
                  case (Some((ts, te)), Some((es, ee))) =>
                    candidates += new CallCandidate(
                      ts,
                      te,
                      es,
                      ee,
                      allocStart,
                      sym,
                      qualOpt = None,
                      insertedApply = false
                    )
                  case _ => ()
                }
                argLists.foreach(_.foreach(traverse))

              case sel @ Select(qual, _)
                  if sel.symbol != null && sel.symbol != NoSymbol &&
                    (sel.symbol.isMethod || sel.symbol.isConstructor) =>
                markHandled(sel)
                val sym = sel.symbol
                val isApplyName = sym.name == termNames.apply
                val sameSpanAsQual =
                  sel.pos.isRange && qual.pos.isRange &&
                    sel.pos.start == qual.pos.start && sel.pos.end == qual.pos.end
                val explicitNameSpan =
                  if (isApplyName && sameSpanAsQual) None
                  else explicitSelectNameSpan(sel)
                val insertedApply = isApplyName && explicitNameSpan.isEmpty
                val qualIsOrdinaryDef =
                  insertedApply && isOrdinaryMethodDef(unwrapQualSymbol(qual))
                if (
                  !isSyntheticDefaultArgGetter(sym, sel) && !qualIsOrdinaryDef
                ) {
                  val tokSpan =
                    if (insertedApply) qualifierTokenSpan(qual)
                    else explicitNameSpan.orElse(spanOf(sel.pos))
                  val exprSpan = visibleExprSpan(app, sel)
                  if (insertedApply) {
                    markInsertedApplyQualifier(qual)
                  }
                  (tokSpan, exprSpan) match {
                    case (Some((ts, te)), Some((es, ee))) =>
                      if (sym.isMacro) {
                        macros += new MacroSpan(
                          ts,
                          te,
                          es,
                          ee,
                          "SCALA2_MACRO_CALL"
                        )
                      } else {
                        candidates += new CallCandidate(
                          ts,
                          te,
                          es,
                          ee,
                          ts,
                          sym,
                          qualOpt = Some(qual),
                          insertedApply = insertedApply
                        )
                      }
                    case _ => ()
                  }
                }
                traverse(qual)
                argLists.foreach(_.foreach(traverse))

              case id @ Ident(_)
                  if id.symbol != null && id.symbol != NoSymbol &&
                    (id.symbol.isMethod || id.symbol.isConstructor) =>
                markHandled(id)
                val sym = id.symbol
                if (!isSyntheticDefaultArgGetter(sym, id)) {
                  val tokSpan = spanOf(id.pos)
                  val exprSpan = visibleExprSpan(app, id)
                  (tokSpan, exprSpan) match {
                    case (Some((ts, te)), Some((es, ee))) =>
                      if (sym.isMacro) {
                        macros += new MacroSpan(
                          ts,
                          te,
                          es,
                          ee,
                          "SCALA2_MACRO_CALL"
                        )
                      } else {
                        candidates += new CallCandidate(
                          ts,
                          te,
                          es,
                          ee,
                          ts,
                          sym,
                          qualOpt = None,
                          insertedApply = false
                        )
                      }
                    case _ => ()
                  }
                }
                argLists.foreach(_.foreach(traverse))

              case _ =>
                super.traverse(tree)
            }

          case ta @ TypeApply(fun, _)
              if !insertedApplyQualifiers.containsKey(ta) =>
            fun match {
              case sel @ Select(qual, _)
                  if !insertedApplyQualifiers.containsKey(sel) &&
                    sel.symbol != null && sel.symbol != NoSymbol &&
                    (sel.symbol.isMethod || sel.symbol.isConstructor) =>
                markHandled(sel)
                val sym = sel.symbol
                if (!isSyntheticDefaultArgGetter(sym, sel)) {
                  val tokSpan =
                    explicitSelectNameSpan(sel).orElse(spanOf(sel.pos))
                  val exprSpan = spanOf(ta.pos).orElse(spanOf(sel.pos))
                  (tokSpan, exprSpan) match {
                    case (Some((ts, te)), Some((es, ee))) =>
                      if (sym.isMacro) {
                        macros += new MacroSpan(
                          ts,
                          te,
                          es,
                          ee,
                          "SCALA2_MACRO_CALL"
                        )
                      } else {
                        candidates += new CallCandidate(
                          ts,
                          te,
                          es,
                          ee,
                          ts,
                          sym,
                          qualOpt = Some(qual),
                          insertedApply = false
                        )
                      }
                    case _ => ()
                  }
                }
                traverse(qual)

              case id @ Ident(_)
                  if !insertedApplyQualifiers.containsKey(id) &&
                    id.symbol != null && id.symbol != NoSymbol &&
                    (id.symbol.isMethod || id.symbol.isConstructor) =>
                markHandled(id)
                val sym = id.symbol
                if (!isSyntheticDefaultArgGetter(sym, id)) {
                  val tokSpan = spanOf(id.pos)
                  val exprSpan = spanOf(ta.pos).orElse(tokSpan)
                  (tokSpan, exprSpan) match {
                    case (Some((ts, te)), Some((es, ee))) =>
                      if (sym.isMacro) {
                        macros += new MacroSpan(
                          ts,
                          te,
                          es,
                          ee,
                          "SCALA2_MACRO_CALL"
                        )
                      } else {
                        candidates += new CallCandidate(
                          ts,
                          te,
                          es,
                          ee,
                          ts,
                          sym,
                          qualOpt = None,
                          insertedApply = false
                        )
                      }
                    case _ => ()
                  }
                }

              case _ =>
                super.traverse(tree)
            }

          case sel @ Select(qual, _)
              if !insertedApplyQualifiers.containsKey(sel) &&
                sel.symbol != null && sel.symbol != NoSymbol &&
                sel.symbol.isMethod && !sel.symbol.isConstructor =>
            val sym = sel.symbol
            if (!isSyntheticDefaultArgGetter(sym, sel)) {
              val tokSpan = explicitSelectNameSpan(sel)
              val exprSpan = spanOf(sel.pos)
              (tokSpan, exprSpan) match {
                case (Some((ts, te)), Some((es, ee))) =>
                  if (sym.isMacro) {
                    macros += new MacroSpan(ts, te, es, ee, "SCALA2_MACRO_CALL")
                  } else {
                    candidates += new CallCandidate(
                      ts,
                      te,
                      es,
                      ee,
                      ts,
                      sym,
                      qualOpt = Some(qual),
                      insertedApply = false
                    )
                  }
                case _ => ()
              }
            }
            traverse(qual)

          case id @ Ident(_)
              if !insertedApplyQualifiers.containsKey(id) &&
                id.symbol != null && id.symbol != NoSymbol &&
                id.symbol.isMethod && !id.symbol.isConstructor =>
            val sym = id.symbol
            if (!isSyntheticDefaultArgGetter(sym, id)) {
              spanOf(id.pos).foreach { case (ts, te) =>
                if (sym.isMacro) {
                  macros += new MacroSpan(ts, te, ts, te, "SCALA2_MACRO_CALL")
                } else {
                  candidates += new CallCandidate(
                    ts,
                    te,
                    ts,
                    te,
                    ts,
                    sym,
                    qualOpt = None,
                    insertedApply = false
                  )
                }
              }
            }

          case _ =>
            super.traverse(tree)
        }
      }

      private def unwrapApplyChain(
          outer: Apply
      ): (Tree, List[List[Tree]]) = {
        val argsBuf = mutable.ListBuffer.empty[List[Tree]]
        var cur: Tree = outer
        val targetSym = outer.symbol
        var done = false
        while (!done) {
          cur match {
            case a @ Apply(inner @ Apply(_, _), args)
                if inner.symbol == targetSym && targetSym != NoSymbol =>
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

      private def traverseExpandeeArgs(
          expandee: Tree,
          tokStart: Int,
          tokEnd: Int
      ): Unit = {
        expandee match {
          case Apply(fun, args) =>
            traverseExpandeeArgs(fun, tokStart, tokEnd)
            args.foreach { arg =>
              spanOf(arg.pos).foreach { case (s, e) =>
                if (e <= tokStart || s >= tokEnd) traverse(arg)
              }
            }
          case TypeApply(fun, _) =>
            traverseExpandeeArgs(fun, tokStart, tokEnd)
          case Select(qual, _) =>
            spanOf(qual.pos).foreach { case (s, e) =>
              if (e <= tokStart || s >= tokEnd) traverse(qual)
            }
          case _ => ()
        }
      }
    }

    collect.traverse(body)

    if (boundExceeded) None
    else {
      val results = new JsonArray()
      positions.asScala.foreach { reqPos =>
        results.add(matchPosition(reqPos, candidates, macros))
      }
      Some(results)
    }
  }

  private def matchPosition(
      reqPos: LspPosition,
      candidates: mutable.ArrayBuffer[CallCandidate],
      macros: mutable.ArrayBuffer[MacroSpan]
  ): JsonObject = {
    lspPositionToOffset(reqPos) match {
      case None =>
        positionResultJson(
          reqPos,
          status = "UNAVAILABLE",
          reason = Some("POSITION_OUT_OF_RANGE"),
          tokenRange = None,
          exprRange = None,
          selected = None
        )
      case Some(offset) =>
        val tokenMacros =
          macros.filter(m => offset >= m.tokenStart && offset < m.tokenEnd)
        if (tokenMacros.nonEmpty) {
          val best = tokenMacros.minBy(m =>
            (m.tokenEnd - m.tokenStart, m.exprEnd - m.exprStart)
          )
          positionResultJson(
            reqPos,
            status = "MACRO_EXPANDED",
            reason = Some(best.reason),
            tokenRange = Some((best.tokenStart, best.tokenEnd)),
            exprRange = Some((best.exprStart, best.exprEnd)),
            selected = None
          )
        } else {
          val exactTokenMatches = candidates.filter(c =>
            (offset >= c.tokenStart && offset < c.tokenEnd) ||
              (c.allocStart >= 0 && offset >= c.allocStart && offset < c.tokenEnd)
          )
          if (exactTokenMatches.nonEmpty) {
            val minWidth =
              exactTokenMatches.map(c => c.tokenEnd - c.tokenStart).min
            val narrowest = exactTokenMatches.filter(c =>
              (c.tokenEnd - c.tokenStart) == minWidth
            )
            val deduped = mutable.LinkedHashMap.empty[String, CallCandidate]
            narrowest.foreach { c =>
              val key = safeSemanticdbSymbol(c.symbol)
              if (key.nonEmpty && !deduped.contains(key)) {
                deduped.put(key, c)
              }
            }
            if (deduped.isEmpty) {
              positionResultJson(
                reqPos,
                status = "UNAVAILABLE",
                reason = Some("SYMBOL_UNAVAILABLE"),
                tokenRange =
                  Some((narrowest.head.tokenStart, narrowest.head.tokenEnd)),
                exprRange =
                  Some((narrowest.head.exprStart, narrowest.head.exprEnd)),
                selected = None
              )
            } else if (deduped.size > 1) {
              val first = deduped.values.head
              positionResultJson(
                reqPos,
                status = "AMBIGUOUS",
                reason = Some("MULTIPLE_SELECTED_CALLABLES"),
                tokenRange = Some((first.tokenStart, first.tokenEnd)),
                exprRange = Some((first.exprStart, first.exprEnd)),
                selected = None
              )
            } else {
              val chosen = deduped.values.head
              val callableJson = buildSelectedCallableJson(chosen)
              positionResultJson(
                reqPos,
                status = "AVAILABLE",
                reason = None,
                tokenRange = Some((chosen.tokenStart, chosen.tokenEnd)),
                exprRange = Some((chosen.exprStart, chosen.exprEnd)),
                selected = Some(callableJson)
              )
            }
          } else {
            val enclosingMacros =
              macros.filter(m => offset >= m.exprStart && offset < m.exprEnd)
            if (enclosingMacros.nonEmpty) {
              val best = enclosingMacros.minBy(m => m.exprEnd - m.exprStart)
              positionResultJson(
                reqPos,
                status = "MACRO_EXPANDED",
                reason = Some(best.reason),
                tokenRange = Some((best.tokenStart, best.tokenEnd)),
                exprRange = Some((best.exprStart, best.exprEnd)),
                selected = None
              )
            } else {
              positionResultJson(
                reqPos,
                status = "UNAVAILABLE",
                reason = Some("NO_CALLSITE_AT_POSITION"),
                tokenRange = None,
                exprRange = None,
                selected = None
              )
            }
          }
        }
    }
  }

  private def buildSelectedCallableJson(c: CallCandidate): JsonObject = {
    val sym = c.symbol
    val rawOwner = sym.owner
    val isJavaDefined = sym.isJavaDefined
    val isStatic =
      (isJavaDefined && (rawOwner.isModuleClass || sym.hasFlag(gf.STATIC))) ||
        (!isJavaDefined && sym.hasFlag(gf.STATIC) && !rawOwner.isModuleClass)
    val owner = normalizeOwnerSymbol(rawOwner)
    val semSym = safeSemanticdbSymbol(sym)
    val ownerSym = safeSemanticdbSymbol(owner)
    val isOwnerObject = owner.isModuleClass && !owner.isJavaDefined
    val isOwnerInterface = owner.isInterface || owner.isTrait
    val isOwnerFinal = owner.isFinal || isOwnerObject
    val isConstructor = sym.isConstructor
    val isAbstract = sym.isDeferred || (!isConstructor && sym.isAbstract)
    val isFinal = sym.isFinal
    val isPrivate = sym.isPrivate
    val isPrivateThis = sym.isPrivateLocal
    val isDefaultMethod =
      isOwnerInterface && !isAbstract && !isStatic && !isConstructor
    val isNative = sym.hasAnnotation(definitions.NativeAttr)
    val isSynthetic = sym.isSynthetic
    val isMacro = sym.isMacro
    val memberName =
      if (isConstructor) "<init>"
      else sym.name.encodedName.toString
    val isSyntheticApply =
      memberName == "apply" && (isSynthetic || c.insertedApply)
    val binaryOwner = jvmInternalName(owner)
    val descriptor = erasedJvmDescriptor(sym)

    val obj = new JsonObject()
    obj.addProperty("semanticdbSymbol", semSym)
    obj.addProperty("ownerSymbol", ownerSym)
    addNullableString(obj, "binaryOwner", binaryOwner)
    obj.addProperty("memberName", memberName)
    addNullableString(obj, "erasedJvmDescriptor", descriptor)
    obj.addProperty("isConstructor", isConstructor)
    obj.addProperty("isSyntheticApply", isSyntheticApply)
    obj.addProperty("isAbstract", isAbstract)
    obj.addProperty("isFinal", isFinal)
    obj.addProperty("isStatic", isStatic)
    obj.addProperty("isPrivate", isPrivate)
    obj.addProperty("isPrivateThis", isPrivateThis)
    obj.addProperty("isDefaultMethod", isDefaultMethod)
    obj.addProperty("isNative", isNative)
    obj.addProperty("isSynthetic", isSynthetic)
    obj.addProperty("isMacro", isMacro)
    obj.addProperty("isInline", false)
    obj.addProperty("isTransparent", false)
    obj.addProperty("isOwnerInterface", isOwnerInterface)
    obj.addProperty("isOwnerFinal", isOwnerFinal)
    obj.addProperty("isOwnerObject", isOwnerObject)
    obj.addProperty("isJavaDefined", isJavaDefined)
    obj.add("origin", buildOriginJson(sym, owner))
    buildReceiverJson(c, owner, ownerSym) match {
      case Some(recv) => obj.add("receiver", recv)
      case None => obj.add("receiver", JsonNull.INSTANCE)
    }
    obj
  }

  private def buildOriginJson(sym: Symbol, owner: Symbol): JsonObject = {
    val afOpt = firstAssociatedFile(sym, owner)
    val obj = new JsonObject()
    afOpt match {
      case None =>
        obj.addProperty("kind", "UNKNOWN")
        obj.add("containerPath", JsonNull.INSTANCE)
        obj.add("entryPath", JsonNull.INSTANCE)
        obj.add("jdkModule", JsonNull.INSTANCE)
      case Some(af) =>
        val (kind, container, entry, jdkModule) = classifyAbstractFile(af)
        obj.addProperty("kind", kind)
        addNullableString(obj, "containerPath", container)
        addNullableString(obj, "entryPath", entry)
        addNullableString(obj, "jdkModule", jdkModule)
    }
    obj
  }

  private def firstAssociatedFile(
      sym: Symbol,
      owner: Symbol
  ): Option[AbstractFile] = {
    val candidates = List(
      sym.associatedFile,
      owner.associatedFile,
      if (owner.isModuleClass) owner.sourceModule.associatedFile else null,
      sym.enclosingTopLevelClass.associatedFile
    )
    candidates.find(af =>
      af != null && af != scala.reflect.io.NoAbstractFile && af.path != null && af.path.nonEmpty
    )
  }

  private def classifyAbstractFile(
      af: AbstractFile
  ): (String, Option[String], Option[String], Option[String]) = {
    val rawPath = af.path.replace('\\', '/')
    val configuredRelease =
      try Option(compiler.settings.release.value).map(_.trim).filter(_.nonEmpty)
      catch { case _: Throwable => None }

    // Check JDK jrt / /modules/<mod>/<entry>
    extractJdkModuleEntry(rawPath) match {
      case Some((mod, entry)) =>
        return ("BOOTCLASSPATH_OR_JDK", None, Some(entry), Some(mod))
      case None => ()
    }

    // Check NIO Path URI for JDK jrt: or lib/ct.sym (!/<releaseCodes>/<jdkModule>/<entry>.sig)
    // produced by `-release N` compilation (e.g. sbt-typelevel `-release 8`).
    extractNioUri(af).foreach { uri =>
      extractJdkModuleEntry(uri) match {
        case Some((mod, entry)) =>
          return ("BOOTCLASSPATH_OR_JDK", None, Some(entry), Some(mod))
        case None => ()
      }
      extractCtSymUriModuleEntry(uri, configuredRelease) match {
        case Some((mod, entry)) =>
          return ("BOOTCLASSPATH_OR_JDK", None, Some(entry), Some(mod))
        case None => ()
      }
    }

    // Scala 2.12 PlainNioFile keeps `nioPath` private; when `-release N` is active and
    // `af.file == null` (virtual NIO filesystem such as ct.sym), validate the exact
    // `/<releaseCodes>/<jdkModule>/<entry>.sig` entry against the configured release.
    if (
      configuredRelease.nonEmpty &&
      af.isInstanceOf[scala.reflect.io.PlainNioFile] &&
      (try af.file == null
      catch { case _: Throwable => true })
    ) {
      extractCtSymPathModuleEntry(rawPath, configuredRelease) match {
        case Some((mod, entry)) =>
          return ("BOOTCLASSPATH_OR_JDK", None, Some(entry), Some(mod))
        case None => ()
      }
    }

    // Check underlyingSource (e.g. ZipArchive JAR)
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
          else if (entry.endsWith(".sjsir")) "SCALAJS_IR"
          else "DEPENDENCY_JAR"
        return (kind, Some(container), Some(entry), None)
      case _ => ()
    }

    // Check inline jar(entry) or jar:file:...!/entry syntax
    val jarParenIdx = rawPath.indexOf(".jar(")
    if (jarParenIdx > 0 && rawPath.endsWith(")")) {
      val container = rawPath.substring(0, jarParenIdx + 4)
      val entry =
        rawPath.substring(jarParenIdx + 5, rawPath.length - 1).stripPrefix("/")
      val kind =
        if (isBootclasspathJar(container)) "BOOTCLASSPATH_OR_JDK"
        else if (entry.endsWith(".sjsir")) "SCALAJS_IR"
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
        else if (entry.endsWith(".sjsir")) "SCALAJS_IR"
        else "DEPENDENCY_JAR"
      return (kind, Some(container), Some(entry), None)
    }

    val absPath =
      Option(af.file)
        .map(_.getAbsolutePath.replace('\\', '/'))
        .getOrElse(rawPath)
    if (absPath.endsWith(".scala") || absPath.endsWith(".java")) {
      ("WORKSPACE_FILE", None, Some(absPath), None)
    } else if (absPath.endsWith(".class") || absPath.endsWith(".tasty")) {
      ("WORKSPACE_CLASS_DIR", None, Some(absPath), None)
    } else if (absPath.endsWith(".sjsir")) {
      ("SCALAJS_IR", None, Some(absPath), None)
    } else {
      ("UNKNOWN", None, Some(absPath), None)
    }
  }

  private def extractNioUri(af: AbstractFile): Option[String] = {
    try {
      val m = af.getClass.getMethod("nioPath")
      Option(m.invoke(af)).collect { case p: java.nio.file.Path =>
        p.toUri.toString
      }
    } catch {
      case _: Throwable => None
    }
  }

  private def ctSymReleaseCode(release: String): Option[Char] = {
    try {
      val n = release.trim.toInt
      if (n >= 7 && n <= 35)
        Some(Character.toUpperCase(Character.forDigit(n, 36)))
      else None
    } catch {
      case _: NumberFormatException => None
    }
  }

  private def extractCtSymUriModuleEntry(
      uri: String,
      expectedRelease: Option[String]
  ): Option[(String, String)] = {
    val bangIdx = uri.indexOf("!/")
    if (!uri.startsWith("jar:file:") || bangIdx <= 0) return None
    val container = uri.substring(0, bangIdx).replace('\\', '/')
    if (!container.endsWith("/lib/ct.sym")) return None
    val entryPath = uri.substring(bangIdx + 1)
    extractCtSymPathModuleEntry(entryPath, expectedRelease)
  }

  private def extractCtSymPathModuleEntry(
      path: String,
      expectedRelease: Option[String]
  ): Option[(String, String)] = {
    val normalized = path.replace('\\', '/').stripPrefix("/")
    if (!normalized.endsWith(".sig") || normalized.contains("..")) return None
    val firstSlash = normalized.indexOf('/')
    if (firstSlash <= 0) return None
    val releaseCodes = normalized.substring(0, firstSlash)
    if (
      releaseCodes.isEmpty ||
      !releaseCodes
        .forall(ch => (ch >= '0' && ch <= '9') || (ch >= 'A' && ch <= 'Z'))
    ) return None
    expectedRelease.foreach { rel =>
      ctSymReleaseCode(rel) match {
        case Some(code) if releaseCodes.indexOf(code) >= 0 => ()
        case _ => return None
      }
    }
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
    if (slash > 0 && slash + 1 < normalized.length) {
      Some((normalized.substring(0, slash), normalized.substring(slash + 1)))
    } else None
  }

  private def extractJarEntryPath(
      rawPath: String,
      container: String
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

  private def normalizeOwnerSymbol(sym: Symbol): Symbol = {
    val mod = if (sym.isModule) sym.moduleClass else sym
    if (
      mod.isModuleClass && mod.isJavaDefined && mod.companionClass != NoSymbol
    )
      mod.companionClass
    else mod
  }

  private def extractConcreteReceiverSymbol(
      tpe: Type,
      targetOwner: Symbol,
      visited: Set[Symbol] = Set.empty
  ): Symbol = {
    val norm = tpe.widen.dealias
    norm match {
      case ExistentialType(_, underlying) =>
        extractConcreteReceiverSymbol(underlying, targetOwner, visited)
      case RefinedType(parents, _) =>
        val parentSyms = parents.flatMap { p =>
          val sym = extractConcreteReceiverSymbol(p, targetOwner, visited)
          if (sym != null && sym != NoSymbol && !sym.isRefinementClass)
            Some(sym)
          else None
        }
        parentSyms
          .find(s => sameOwner(normalizeOwnerSymbol(s), targetOwner))
          .orElse(
            parentSyms.find(s =>
              normalizeOwnerSymbol(s).isSubClass(targetOwner)
            )
          )
          .orElse(parentSyms.headOption)
          .getOrElse(NoSymbol)
      case _ =>
        val sym = norm.typeSymbol
        if (sym == null || sym == NoSymbol || sym.isRefinementClass) NoSymbol
        else if (sym == definitions.RepeatedParamClass) definitions.SeqClass
        else if (sym == definitions.JavaRepeatedParamClass)
          definitions.ArrayClass
        else if (
          sym.isAbstractType || sym.isTypeParameter || sym.isTypeSkolem
        ) {
          if (visited.contains(sym)) NoSymbol
          else {
            val hi =
              try norm.bounds.hi
              catch { case _: Throwable => NoType }
            if (hi != null && hi != NoType && !hi.isError && hi != norm)
              extractConcreteReceiverSymbol(hi, targetOwner, visited + sym)
            else NoSymbol
          }
        } else sym
    }
  }

  private def buildReceiverJson(
      c: CallCandidate,
      targetOwner: Symbol,
      targetOwnerSym: String
  ): Option[JsonObject] = {
    if (c.symbol.isConstructor) return None
    c.qualOpt match {
      case Some(qual) =>
        val qualSym = qual.symbol
        if (qualSym != null && (qualSym.isPackage || qualSym.isPackageClass)) {
          None
        } else if (qual.tpe == null || qual.tpe == NoType || qual.tpe.isError) {
          None
        } else {
          val rawRecv = extractConcreteReceiverSymbol(qual.tpe, targetOwner)
          if (
            rawRecv == null || rawRecv == NoSymbol ||
            rawRecv.isPackage || rawRecv.isPackageClass || rawRecv.isRefinementClass
          ) {
            None
          } else {
            val recvOwner = normalizeOwnerSymbol(rawRecv)
            Some(receiverEvidenceObject(recvOwner, targetOwner, targetOwnerSym))
          }
        }
      case None =>
        if (targetOwner.isModuleClass && !targetOwner.isPackageClass) {
          Some(receiverEvidenceObject(targetOwner, targetOwner, targetOwnerSym))
        } else {
          None
        }
    }
  }

  private def receiverEvidenceObject(
      recvOwner: Symbol,
      targetOwner: Symbol,
      targetOwnerSym: String
  ): JsonObject = {
    val recvOwnerSym = safeSemanticdbSymbol(recvOwner)
    val recvBinary = jvmInternalName(recvOwner)
    val (relKind, chain) =
      if (sameOwner(recvOwner, targetOwner)) {
        ("EXACT_OWNER", Nil)
      } else if (isCompanionPair(recvOwner, targetOwner)) {
        ("COMPANION_OBJECT", Nil)
      } else if (recvOwner.isSubClass(targetOwner)) {
        (
          "SUBTYPE",
          computeSupertypeChain(
            recvOwner,
            targetOwner,
            recvOwnerSym,
            targetOwnerSym
          )
        )
      } else if (recvOwnerSym.nonEmpty) {
        ("UNKNOWN", Nil)
      } else {
        ("NONE", Nil)
      }
    val obj = new JsonObject()
    obj.addProperty("ownerSymbol", recvOwnerSym)
    addNullableString(obj, "binaryOwner", recvBinary)
    obj.addProperty("relationshipKind", relKind)
    val arr = new JsonArray()
    chain.foreach(arr.add)
    obj.add("supertypeChain", arr)
    obj
  }

  private def sameOwner(a: Symbol, b: Symbol): Boolean = {
    val na = if (a.isModule) a.moduleClass else a
    val nb = if (b.isModule) b.moduleClass else b
    na == nb || (safeSemanticdbSymbol(na).nonEmpty && safeSemanticdbSymbol(
      na
    ) == safeSemanticdbSymbol(nb))
  }

  private def isCompanionPair(a: Symbol, b: Symbol): Boolean = {
    val na = if (a.isModule) a.moduleClass else a
    val nb = if (b.isModule) b.moduleClass else b
    (na.isModuleClass && na.companionClass == nb) ||
    (nb.isModuleClass && nb.companionClass == na)
  }

  private def computeSupertypeChain(
      recvOwner: Symbol,
      targetOwner: Symbol,
      recvOwnerSym: String,
      targetOwnerSym: String
  ): List[String] = {
    // BFS over direct parents to get the shortest clean inheritance chain.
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
        val parents =
          try {
            cur.info.parents
              .map(_.dealias.typeSymbol)
              .filter(p => p != null && p != NoSymbol)
          } catch {
            case _: Throwable => Nil
          }
        parents.foreach { p =>
          val np = if (p.isModule) p.moduleClass else p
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
      val base = recvOwner.baseClasses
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

  private def jvmInternalName(sym: Symbol): Option[String] = {
    if (
      sym == null || sym == NoSymbol || sym.isPackage || sym.isPackageClass ||
      (sym.isTerm && !sym.isModule)
    ) {
      None
    } else {
      val cls = if (sym.isModule) sym.moduleClass else sym
      try {
        val isScalaObj = cls.isModuleClass && !cls.isJavaDefined
        val pkgParts = mutable.ListBuffer.empty[String]
        val clsParts = mutable.ListBuffer.empty[String]
        var cur = cls
        var guard = 0
        while (cur != null && cur != NoSymbol && guard < 64) {
          guard += 1
          if (cur.isPackageClass || cur.isPackage) {
            if (
              !cur.isRoot && !cur.isEmptyPackageClass && !cur.isEmptyPackage
            ) {
              pkgParts.prepend(cur.name.encodedName.toString)
            }
          } else if (cur.isClass || cur.isModuleClass || cur.isModule) {
            val nm = cur.name.encodedName.toString.stripSuffix("$")
            if (nm.nonEmpty) clsParts.prepend(nm)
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
      } catch {
        case _: Throwable => None
      }
    }
  }

  private def erasedJvmDescriptor(sym: Symbol): Option[String] = {
    try {
      val tpe =
        if (
          erasurePhase != null && erasurePhase != scala.reflect.internal.NoPhase
        )
          enteringErasure(sym.tpe)
        else sym.tpe
      val (paramTypes, retType) = flattenMethodType(tpe)
      val sb = new java.lang.StringBuilder()
      sb.append('(')
      paramTypes.foreach { pt =>
        sb.append(jvmTypeDescriptor(pt, isReturn = false, depth = 0))
      }
      sb.append(')')
      if (sym.isConstructor) sb.append('V')
      else sb.append(jvmTypeDescriptor(retType, isReturn = true, depth = 0))
      Some(sb.toString)
    } catch {
      case _: Throwable => None
    }
  }

  private def flattenMethodType(tpe: Type): (List[Type], Type) = {
    val params = mutable.ListBuffer.empty[Type]
    var cur = tpe.dealias
    var loop = true
    var guard = 0
    while (loop && guard < 32) {
      guard += 1
      cur match {
        case PolyType(_, res) =>
          cur = res.dealias
        case MethodType(ps, res) =>
          ps.foreach(p => params += p.tpe)
          cur = res.dealias
        case NullaryMethodType(res) =>
          cur = res.dealias
        case _ =>
          loop = false
      }
    }
    (params.toList, cur)
  }

  private def jvmTypeDescriptor(
      tpe: Type,
      isReturn: Boolean,
      depth: Int,
      inArray: Boolean = false
  ): String = {
    if (depth > 16 || tpe == null || tpe == NoType) return "Ljava/lang/Object;"
    val rawSym = tpe.typeSymbol
    if (rawSym == definitions.ByNameParamClass) {
      return "Lscala/Function0;"
    }
    if (rawSym == definitions.RepeatedParamClass) {
      val seqName = jvmInternalName(definitions.SeqClass).getOrElse(
        "scala/collection/immutable/Seq"
      )
      return s"L$seqName;"
    }
    if (rawSym == definitions.JavaRepeatedParamClass) {
      val elem = tpe.typeArgs.headOption.getOrElse(definitions.ObjectTpe)
      return "[" + jvmTypeDescriptor(
        elem,
        isReturn = false,
        depth + 1,
        inArray = true
      )
    }

    val dealias = tpe.dealiasWiden
    val sym = dealias.typeSymbol
    if (sym == definitions.UnitClass) {
      if (isReturn) "V" else "Lscala/runtime/BoxedUnit;"
    } else if (sym == definitions.BooleanClass) "Z"
    else if (sym == definitions.ByteClass) "B"
    else if (sym == definitions.ShortClass) "S"
    else if (sym == definitions.CharClass) "C"
    else if (sym == definitions.IntClass) "I"
    else if (sym == definitions.LongClass) "J"
    else if (sym == definitions.FloatClass) "F"
    else if (sym == definitions.DoubleClass) "D"
    else if (
      sym == definitions.AnyClass || sym == definitions.AnyRefClass || sym == definitions.ObjectClass
    ) {
      "Ljava/lang/Object;"
    } else if (sym == definitions.NothingClass) {
      "Lscala/runtime/Nothing$;"
    } else if (sym == definitions.NullClass) {
      "Lscala/runtime/Null$;"
    } else if (sym == definitions.ArrayClass) {
      dealias.typeArgs.headOption match {
        case Some(elem) =>
          val elemSym = elem.dealiasWiden.typeSymbol
          if (elemSym.isTypeParameter || elemSym.isAbstractType)
            "Ljava/lang/Object;"
          else
            "[" + jvmTypeDescriptor(
              elem,
              isReturn = false,
              depth + 1,
              inArray = true
            )
        case None => "[Ljava/lang/Object;"
      }
    } else if (sym.isTypeParameter || sym.isAbstractType) {
      val hi = dealias.bounds.hi
      if (hi == null || hi == NoType || hi =:= dealias) "Ljava/lang/Object;"
      else jvmTypeDescriptor(hi, isReturn = false, depth + 1, inArray = inArray)
    } else if (!inArray && sym.isDerivedValueClass) {
      sym.primaryConstructor.info.paramLists.headOption
        .flatMap(_.headOption)
        .map(p =>
          jvmTypeDescriptor(p.tpe, isReturn = false, depth + 1, inArray = false)
        )
        .getOrElse("Ljava/lang/Object;")
    } else {
      dealias match {
        case RefinedType(parents, _) =>
          val firstConcrete = parents.find { p =>
            val ps = p.typeSymbol
            ps != definitions.AnyClass && ps != definitions.AnyRefClass && ps != definitions.ObjectClass
          }
          firstConcrete
            .map(
              jvmTypeDescriptor(
                _,
                isReturn = false,
                depth + 1,
                inArray = inArray
              )
            )
            .getOrElse("Ljava/lang/Object;")
        case _ =>
          jvmInternalName(sym) match {
            case Some(internal) => s"L$internal;"
            case None => "Ljava/lang/Object;"
          }
      }
    }
  }

  private def safeSemanticdbSymbol(sym: Symbol): String =
    if (sym == null || sym == NoSymbol) ""
    else
      try {
        val target = if (sym.isModuleClass) sym.sourceModule else sym
        val res = symbolId(target)
        if (res != null && res.nonEmpty) res
        else Option(symbolId(sym)).getOrElse("")
      } catch {
        case _: Throwable => ""
      }

  private def isSyntheticDefaultArgGetter(sym: Symbol, tree: Tree): Boolean = {
    if (sym == null || sym == NoSymbol || !sym.isDefaultGetter) return false
    val tokSpan = tree match {
      case sel: Select => explicitSelectNameSpan(sel).orElse(spanOf(sel.pos))
      case _ => spanOf(tree.pos)
    }
    val explicitInSource = tokSpan.exists { case (s, e) =>
      val slice = code.substring(s, e)
      val decoded = sym.name.decodedName.toString
      val encoded = sym.name.encodedName.toString
      slice.contains(decoded) || slice.contains(encoded)
    }
    !explicitInSource
  }

  private def unwrapQualSymbol(q: Tree): Symbol =
    q match {
      case TypeApply(fun, _) => unwrapQualSymbol(fun)
      case _ => q.symbol
    }

  private def isOrdinaryMethodDef(s: Symbol): Boolean =
    s != null && s != NoSymbol &&
      s.isMethod &&
      !s.isAccessor &&
      !s.isCaseAccessor &&
      !s.isParamAccessor &&
      !s.isModule &&
      !s.isStable

  private def spanOf(pos: Position): Option[(Int, Int)] =
    if (
      pos == null || !pos.isRange || !acceptsPosition(
        pos
      ) || pos.start < 0 || pos.end > code.length || pos.start >= pos.end
    ) None
    else Some((pos.start, pos.end))

  private def visibleExprSpan(app: Apply, callee: Tree): Option[(Int, Int)] =
    spanOf(app.pos).orElse(spanOf(callee.pos))

  private def explicitSelectNameSpan(sel: Select): Option[(Int, Int)] = {
    val pos = sel.pos
    if (
      pos == null || !pos.isRange || !acceptsPosition(
        pos
      ) || pos.point < 0 || pos.point >= code.length
    ) None
    else {
      val p = pos.point
      val decoded = sel.name.decodedName.toString
      if (code.charAt(p) == '`') {
        val close = code.indexOf('`', p + 1)
        if (close > p && close + 1 <= pos.end) Some((p, close + 1))
        else None
      } else if (
        decoded.nonEmpty &&
        p + decoded.length <= code.length &&
        code.regionMatches(p, decoded, 0, decoded.length) &&
        p + decoded.length <= pos.end
      ) {
        Some((p, p + decoded.length))
      } else if (
        sel.name != termNames.apply &&
        pos.start <= p && p < pos.end && pos.end <= code.length
      ) {
        Some((p, pos.end))
      } else {
        None
      }
    }
  }

  private def qualifierTokenSpan(qual: Tree): Option[(Int, Int)] =
    qual match {
      case sel: Select => explicitSelectNameSpan(sel).orElse(spanOf(sel.pos))
      case id: Ident => spanOf(id.pos)
      case TypeApply(fun, _) => qualifierTokenSpan(fun)
      case _ => spanOf(qual.pos)
    }

  private def calleeTokenSpanOf(tree: Tree): Option[(Int, Int)] =
    tree match {
      case Apply(fun, _) => calleeTokenSpanOf(fun)
      case TypeApply(fun, _) => calleeTokenSpanOf(fun)
      case sel @ Select(New(tpt), _) => spanOf(tpt.pos).orElse(spanOf(sel.pos))
      case sel: Select =>
        explicitSelectNameSpan(sel).orElse(qualifierTokenSpan(sel.qualifier))
      case id: Ident => spanOf(id.pos)
      case _ => spanOf(tree.pos)
    }

  private def lspPositionToOffset(pos: LspPosition): Option[Int] = {
    if (pos == null) return None
    val line = pos.getLine
    val ch = pos.getCharacter
    if (line < 0 || ch < 0 || line >= lineStarts.length) return None
    val lineStart = lineStarts(line)
    val lineEnd =
      if (line + 1 < lineStarts.length) lineStarts(line + 1) - 1
      else code.length
    val offset = lineStart + ch
    if (offset < lineStart || offset > lineEnd) None
    else Some(offset)
  }

  private def offsetToLspPosition(offset: Int): LspPosition = {
    val clamped = math.max(0, math.min(offset, code.length))
    val found = java.util.Arrays.binarySearch(lineStarts, clamped)
    val line = if (found >= 0) found else -found - 2
    new LspPosition(line, clamped - lineStarts(line))
  }

  private def rangeJson(span: (Int, Int)): JsonObject = {
    val s = offsetToLspPosition(span._1)
    val e = offsetToLspPosition(span._2)
    val obj = new JsonObject()
    obj.add("start", posJson(s))
    obj.add("end", posJson(e))
    obj
  }

  private def posJson(pos: LspPosition): JsonObject = {
    val obj = new JsonObject()
    obj.addProperty("line", pos.getLine)
    obj.addProperty("character", pos.getCharacter)
    obj
  }

  private def positionResultJson(
      reqPos: LspPosition,
      status: String,
      reason: Option[String],
      tokenRange: Option[(Int, Int)],
      exprRange: Option[(Int, Int)],
      selected: Option[JsonObject]
  ): JsonObject = {
    val obj = new JsonObject()
    obj.add("requestPosition", posJson(reqPos))
    obj.addProperty("status", status)
    addNullableString(obj, "reason", reason)
    tokenRange match {
      case Some(r) => obj.add("tokenRange", rangeJson(r))
      case None => obj.add("tokenRange", JsonNull.INSTANCE)
    }
    exprRange match {
      case Some(r) => obj.add("expressionRange", rangeJson(r))
      case None => obj.add("expressionRange", JsonNull.INSTANCE)
    }
    selected match {
      case Some(s) => obj.add("selectedCallable", s)
      case None => obj.add("selectedCallable", JsonNull.INSTANCE)
    }
    obj
  }

  protected final def unavailableDocJson(
      status: String,
      reason: String
  ): String = {
    val root = new JsonObject()
    root.addProperty("uri", uri)
    root.addProperty("md5", md5)
    root.addProperty("status", status)
    root.addProperty("reason", reason)
    root.add("results", new JsonArray())
    root.toString
  }

  private def addNullableString(
      obj: JsonObject,
      key: String,
      value: Option[String]
  ): Unit =
    value match {
      case Some(v) if v != null => obj.addProperty(key, v)
      case _ => obj.add(key, JsonNull.INSTANCE)
    }
}
