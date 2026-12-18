package scala.meta.internal.metals.tastybridge

import java.io.File
import java.util.IdentityHashMap
import java.util.zip.ZipFile
import scala.collection.mutable
import dotty.tools.dotc.Compiler
import dotty.tools.dotc.Driver
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.Symbols
import dotty.tools.dotc.core.TypeErasure
import dotty.tools.dotc.core.Types
import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.fromtasty.ReadTasty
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

  /** Static entrypoint invoked via reflection from Metals. */
  def inspect(requestJson: String): String = {
    try {
      val req = parseRequest(requestJson)
      runInspection(req)
    } catch {
      case t: Throwable =>
        errorResponseJson("UNAVAILABLE", s"BRIDGE_EXCEPTION:${t.getClass.getSimpleName}:${Option(t.getMessage).getOrElse("")}")
    }
  }

  private def runInspection(req: Request): String = {
    val deadlineNanos = System.nanoTime() + req.timeoutMs * 1000000L
    val code = req.sourceText
    val lineStarts: Array[Int] = {
      val buf = mutable.ArrayBuffer[Int](0)
      var i = 0
      while (i < code.length) {
        if (code.charAt(i) == '\n') buf += (i + 1)
        i += 1
      }
      buf.toArray
    }

    val candidates = mutable.ArrayBuffer.empty[CallCandidate]
    val inlineds = mutable.ArrayBuffer.empty[InlinedSpan]
    var visited = 0
    var boundExceeded = false
    var timedOut = false
    var staleProduct = false
    var unitsInspected = 0

    val inspectionPhase = new Phase {
      override def phaseName: String = "codehopCallsiteSelection"

      override def run(using ctx: Context): Unit = {
        if (timedOut || boundExceeded || staleProduct) return
        if (Thread.currentThread().isInterrupted || System.nanoTime() > deadlineNanos) {
          timedOut = true
          return
        }
        val unit = ctx.compilationUnit
        if (unit == null) return
        unitsInspected += 1
        val symBuilder = new CodehopSymbolNamer()
        given q: Quotes = QuotesImpl()
        import q.reflect.*

        val rootTree = unit.tpdTree
        val rootSpan = rootTree.span
        if (rootSpan.exists && rootSpan.end > code.length) {
          staleProduct = true
          return
        }

        val handled = new IdentityHashMap[AnyRef, java.lang.Boolean]()
        val insertedApplyQualifiers = new IdentityHashMap[AnyRef, java.lang.Boolean]()

        def markHandled(t: Tree): Unit =
          handled.put(t.asInstanceOf[AnyRef], java.lang.Boolean.TRUE)
        def isHandled(t: Tree): Boolean =
          handled.containsKey(t.asInstanceOf[AnyRef])

        def tpdOf(t: Tree): tpd.Tree = t.asInstanceOf[tpd.Tree]
        def dsymOf(s: Symbol): Symbols.Symbol = s.asInstanceOf[Symbols.Symbol]

        def spanOf(t: Tree): Option[(Int, Int)] = {
          val sp = tpdOf(t).span
          if (!sp.exists || sp.start < 0 || sp.end > code.length || sp.start >= sp.end) None
          else Some((sp.start, sp.end))
        }

        def explicitSelectNameSpan(sel: Select): Option[(Int, Int)] = {
          val sp = tpdOf(sel).span
          if (!sp.exists || sp.start < 0 || sp.end > code.length || sp.start >= sp.end) return None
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
            case sel: Select => explicitSelectNameSpan(sel).orElse(qualifierTokenSpan(sel.qualifier))
            case id: Ident => spanOf(id)
            case _ => spanOf(t)
          }

        def safeSemanticdbSymbol(s: Symbol): String = {
          val ds = dsymOf(s)
          if (ds == null || !ds.exists) ""
          else
            try {
              val norm =
                if (s.flags.is(Flags.JavaDefined) && s.flags.is(Flags.Module) && s.companionClass != Symbol.noSymbol)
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
              if (rawNm != "<root>" && rawNm != "<empty>" && rawNm != "_root_") {
                pkgParts.prepend(encodedNm)
              }
            } else if (cur.isClassDef || cur.flags.is(Flags.Module)) {
              val cleaned =
                if (encodedNm.endsWith("$")) encodedNm.stripSuffix("$") else encodedNm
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

        def classSymToJvmDesc(sym: Symbols.Symbol, isReturn: Boolean): Option[String] = {
          val defn = ctx.definitions
          if (sym == null || !sym.exists || !sym.isClass) None
          else if (sym eq defn.UnitClass) Some(if (isReturn) "V" else "Lscala/runtime/BoxedUnit;")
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
            jvmInternalName(sym.asInstanceOf[Symbol]).filter(_.nonEmpty).map(n => s"L$n;")
          }
        }

        def flattenMethodType(tpe: Types.Type): (List[Types.Type], Types.Type, Boolean) = {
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

        def erasedTypeToJvmDesc(tp: Types.Type, isReturn: Boolean, depth: Int): Option[String] = {
          if (tp == null || !tp.exists) return None
          if (depth > 16) return Some("Ljava/lang/Object;")
          val stripped =
            try tp.stripTypeVar
            catch { case _: Throwable => tp }
          stripped match {
            case evt: TypeErasure.ErasedValueType =>
              erasedTypeToJvmDesc(evt.erasedUnderlying, isReturn = false, depth + 1)
            case ja: Types.JavaArrayType =>
              erasedTypeToJvmDesc(ja.elemType, isReturn = false, depth + 1).map("[" + _)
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
                if (next == null || !next.exists || (next eq tr)) Some("Ljava/lang/Object;")
                else erasedTypeToJvmDesc(next, isReturn, depth + 1)
              }
            case tpr: Types.TypeParamRef =>
              val hi =
                try tpr.hiBound
                catch { case _: Throwable => Types.NoType }
              if (hi == null || !hi.exists || (hi eq tpr)) Some("Ljava/lang/Object;")
              else erasedTypeToJvmDesc(hi, isReturn = false, depth + 1)
            case tb: Types.TypeBounds =>
              val hi = tb.hi
              if (hi == null || !hi.exists || (hi eq tb)) Some("Ljava/lang/Object;")
              else erasedTypeToJvmDesc(hi, isReturn = false, depth + 1)
            case st: Types.SingletonType =>
              val widened = st.widen
              if (widened == null || !widened.exists || (widened eq st)) None
              else erasedTypeToJvmDesc(widened, isReturn, depth + 1)
            case _ =>
              val cs = stripped.classSymbol
              if (cs != null && cs.exists && cs.isClass) classSymToJvmDesc(cs, isReturn)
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
              manualTypeToJvmDesc(evt.erasedUnderlying, isReturn = false, isJavaDefined, depth + 1, inArray = false)
            case ja: Types.JavaArrayType =>
              manualTypeToJvmDesc(ja.elemType, isReturn = false, isJavaDefined, depth + 1, inArray = true).map("[" + _)
            case at: Types.AnnotatedType =>
              manualTypeToJvmDesc(at.parent, isReturn, isJavaDefined, depth + 1, inArray)
            case ap: Types.AppliedType =>
              val tyconSym = ap.tycon.typeSymbol
              if (tyconSym eq defn.RepeatedParamClass) {
                if (isJavaDefined) {
                  ap.args.headOption match {
                    case Some(elem) =>
                      manualTypeToJvmDesc(elem, isReturn = false, isJavaDefined, depth + 1, inArray = true).map("[" + _)
                    case None => Some("[Ljava/lang/Object;")
                  }
                } else {
                  val seqName = jvmInternalName(defn.SeqClass.asInstanceOf[Symbol]).getOrElse("scala/collection/immutable/Seq")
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
                      manualTypeToJvmDesc(elem, isReturn = false, isJavaDefined, depth + 1, inArray = true).map("[" + _)
                    }
                  case None => Some("[Ljava/lang/Object;")
                }
              } else {
                manualTypeToJvmDesc(ap.tycon, isReturn, isJavaDefined, depth + 1, inArray)
              }
            case and: Types.AndType =>
              manualTypeToJvmDesc(and.tp1, isReturn = false, isJavaDefined, depth + 1, inArray)
                .orElse(Some("Ljava/lang/Object;"))
            case _: Types.OrType =>
              Some("Ljava/lang/Object;")
            case tb: Types.TypeBounds =>
              val hi = tb.hi
              if (hi == null || !hi.exists || (hi eq tb)) Some("Ljava/lang/Object;")
              else manualTypeToJvmDesc(hi, isReturn = false, isJavaDefined, depth + 1, inArray)
            case tpProxy: Types.TypeProxy =>
              val dealt =
                try tpProxy.dealias.widen
                catch { case _: Throwable => tpProxy }
              if (dealt ne tpProxy) {
                manualTypeToJvmDesc(dealt, isReturn, isJavaDefined, depth + 1, inArray)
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
                      if (next == null || !next.exists || (next eq tr)) Some("Ljava/lang/Object;")
                      else manualTypeToJvmDesc(next, isReturn = false, isJavaDefined, depth + 1, inArray)
                    }
                  case tpr: Types.TypeParamRef =>
                    val hi = tpr.hiBound
                    if (hi == null || !hi.exists || (hi eq tpr)) Some("Ljava/lang/Object;")
                    else manualTypeToJvmDesc(hi, isReturn = false, isJavaDefined, depth + 1, inArray)
                  case _ =>
                    val superTp =
                      try tpProxy.translucentSuperType
                      catch { case _: Throwable => Types.NoType }
                    if (superTp == null || !superTp.exists || (superTp eq tpProxy)) None
                    else manualTypeToJvmDesc(superTp, isReturn, isJavaDefined, depth + 1, inArray)
                }
              }
            case ci: Types.ClassInfo =>
              classSymToJvmDesc(ci.cls, isReturn)
            case _ =>
              val cs = stripped.classSymbol
              if (cs != null && cs.exists && cs.isClass) classSymToJvmDesc(cs, isReturn)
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
                val paramDescs = paramTypes.map(pt => erasedTypeToJvmDesc(pt, isReturn = false, depth = 0))
                val retDesc =
                  if (s.isClassConstructor) Some("V")
                  else erasedTypeToJvmDesc(retType, isReturn = true, depth = 0)
                assembleJvmDescriptor(paramDescs, retDesc)
              case None =>
                val isJavaDef = s.flags.is(Flags.JavaDefined)
                val (paramTypes, retType, hasErased) = flattenMethodType(rawInfo)
                if (hasErased) None
                else {
                  val paramDescs = paramTypes.map(pt =>
                    manualTypeToJvmDesc(pt, isReturn = false, isJavaDefined = isJavaDef, depth = 0, inArray = false)
                  )
                  val retDesc =
                    if (s.isClassConstructor) Some("V")
                    else manualTypeToJvmDesc(retType, isReturn = true, isJavaDefined = isJavaDef, depth = 0, inArray = false)
                  assembleJvmDescriptor(paramDescs, retDesc)
                }
            }
          } catch {
            case _: Throwable => None
          }
        }

        def normalizeOwner(rawOwner: Symbol): Symbol =
          if (rawOwner.flags.is(Flags.JavaDefined) && rawOwner.flags.is(Flags.Module) && rawOwner.companionClass != Symbol.noSymbol)
            rawOwner.companionClass
          else if (rawOwner.isValDef && rawOwner.flags.is(Flags.Module) && rawOwner.moduleClass != Symbol.noSymbol)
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
          (na.companionClass != Symbol.noSymbol && sameOwner(na.companionClass, nb)) ||
          (nb.companionClass != Symbol.noSymbol && sameOwner(nb.companionClass, na)) ||
          (na.companionModule != Symbol.noSymbol && sameOwner(na.companionModule, nb)) ||
          (nb.companionModule != Symbol.noSymbol && sameOwner(nb.companionModule, na))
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
                      ci.parents.map(_.typeSymbol.asInstanceOf[Symbol]).filter(_ != Symbol.noSymbol)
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
          val rendered = syms.map(safeSemanticdbSymbol).filter(_.nonEmpty).distinct.take(MaxSupertypeChain)
          if (rendered.nonEmpty) rendered
          else List(recvOwnerSym, targetOwnerSym).filter(_.nonEmpty).distinct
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
              if (qSym != Symbol.noSymbol && qSym.flags.is(Flags.Package)) return None
              val rawRecv =
                try qual.tpe.widen.dealias.typeSymbol
                catch { case _: Throwable => Symbol.noSymbol }
              if (rawRecv == Symbol.noSymbol || rawRecv.flags.is(Flags.Package)) None
              else {
                val recvOwner = normalizeOwner(rawRecv)
                Some(receiverData(recvOwner, targetOwner, targetOwnerSym))
              }
            case None =>
              if (targetOwner.flags.is(Flags.Module) && !targetOwner.flags.is(Flags.Package)) {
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
            try recvOwner.typeRef.baseClasses.exists(b => sameOwner(b, targetOwner))
            catch { case _: Throwable => false }
          val (relKind, chain) =
            if (sameOwner(recvOwner, targetOwner)) ("EXACT_OWNER", Nil)
            else if (isCompanionPair(recvOwner, targetOwner)) ("COMPANION_OBJECT", Nil)
            else if (isSub) ("SUBTYPE", computeSupertypeChain(recvOwner, targetOwner, recvOwnerSym, targetOwnerSym))
            else if (recvOwnerSym.nonEmpty) ("UNKNOWN", Nil)
            else ("NONE", Nil)
          ReceiverData(recvOwnerSym, recvBinary, relKind, chain)
        }

        val workspaceClassDirs: List[String] =
          (req.outputRoot :: req.classpath)
            .filter(e => e != null && e.nonEmpty && !e.endsWith(".jar") && !e.endsWith(".zip"))
            .map(_.replace('\\', '/').stripSuffix("/"))
            .distinct
            .sortBy(-_.length)

        val jarEntryExistsCache = mutable.HashMap.empty[(String, String), Boolean]

        def cachedJarEntryExists(jarPath: String, entryPath: String): Boolean =
          jarEntryExistsCache.getOrElseUpdate(
            (jarPath, entryPath),
            jarEntryExists(jarPath, entryPath),
          )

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
          val (kind, containerOpt, entryOpt, jdkModOpt) = afCandidates.headOption match {
            case None => ("UNKNOWN", None, None, None)
            case Some(af) => classifyAbstractFile(af, workspaceClassDirs, req.workspaceRoot, req.platform)
          }
          val normalizedEntry =
            normalizeJvmTastyOriginEntry(
              platform = req.platform,
              originKind = kind,
              containerOpt = containerOpt,
              entryOpt = entryOpt,
              binaryOwner = binaryOwner,
              jarHasEntry = cachedJarEntryExists,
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
          val isOwnerObject = owner.flags.is(Flags.Module) && !owner.flags.is(Flags.JavaDefined)
          val isOwnerInterface = owner.flags.is(Flags.Trait)
          val isOwnerFinal = owner.flags.is(Flags.Final) || isOwnerObject
          val isConstructor = s.isClassConstructor
          val isStatic =
            s.flags.is(Flags.JavaStatic) ||
              (isJavaDefined && rawOwner.flags.is(Flags.Module))
          val isAbstract =
            s.flags.is(Flags.Deferred) || (!isConstructor && s.flags.is(Flags.Abstract))
          val isFinal = s.flags.is(Flags.Final)
          val isPrivate = s.flags.is(Flags.Private)
          val isPrivateThis = s.flags.is(Flags.PrivateLocal)
          val isDefaultMethod =
            isOwnerInterface && !isAbstract && !isStatic && !isConstructor
          val isNative =
            try s.annotations.exists(_.tpe.typeSymbol.fullName == "scala.native")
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
          val (oKind, oContainer, oEntry, oJdkMod) = classifyOrigin(s, owner, binaryOwner)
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

        val traverser = new TreeTraverser {
          override def traverseTree(tree: Tree)(owner: Symbol): Unit = {
            if (timedOut || boundExceeded) return
            visited += 1
            if (visited > MaxVisitedNodes) {
              boundExceeded = true
              return
            }
            if (
              (visited & 1023) == 0 &&
              (Thread.currentThread().isInterrupted || System.nanoTime() > deadlineNanos)
            ) {
              timedOut = true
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
                      callSym != Symbol.noSymbol && callSym.flags.is(Flags.Macro)
                    val st = if (isMac) "MACRO_EXPANDED" else "INLINE_EXPANDED"
                    val rs = if (isMac) "SCALA3_MACRO_EXPANSION" else "SCALA3_INLINE_EXPANSION"
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        inlineds += InlinedSpan(ts, te, es, ee, st, rs)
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
                    val allocStart = spanOf(n).map(_._1).getOrElse(tokSpan.map(_._1).getOrElse(-1))
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        buildCallable(sym, qualOpt = None, insertedApply = false).foreach { c =>
                          candidates += CallCandidate(ts, te, es, ee, allocStart, c)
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
                    val tokSpan =
                      if (insertedApply) qualifierTokenSpan(qual)
                      else explicitNameSpan.orElse(spanOf(sel))
                    val exprSpan = spanOf(app).orElse(spanOf(sel))
                    if (insertedApply) {
                      insertedApplyQualifiers.put(qual.asInstanceOf[AnyRef], java.lang.Boolean.TRUE)
                    }
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        if (sym.flags.is(Flags.Macro)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "MACRO_EXPANDED", "SCALA3_MACRO_CALL")
                        } else if (sym.flags.is(Flags.Inline)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "INLINE_EXPANDED", "SCALA3_INLINE_CALL")
                        } else {
                          buildCallable(sym, qualOpt = Some(qual), insertedApply = insertedApply).foreach { c =>
                            candidates += CallCandidate(ts, te, es, ee, ts, c)
                          }
                        }
                      case _ => ()
                    }
                    traverseTree(qual)(owner)
                    argLists.foreach(_.foreach(traverseTree(_)(owner)))

                  case id @ Ident(_)
                      if id.symbol != Symbol.noSymbol &&
                        (id.symbol.isDefDef || id.symbol.isClassConstructor) =>
                    markHandled(id)
                    val sym = id.symbol
                    val tokSpan = spanOf(id)
                    val exprSpan = spanOf(app).orElse(tokSpan)
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        if (sym.flags.is(Flags.Macro)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "MACRO_EXPANDED", "SCALA3_MACRO_CALL")
                        } else if (sym.flags.is(Flags.Inline)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "INLINE_EXPANDED", "SCALA3_INLINE_CALL")
                        } else {
                          buildCallable(sym, qualOpt = None, insertedApply = false).foreach { c =>
                            candidates += CallCandidate(ts, te, es, ee, ts, c)
                          }
                        }
                      case _ => ()
                    }
                    argLists.foreach(_.foreach(traverseTree(_)(owner)))

                  case _ =>
                    super.traverseTree(tree)(owner)
                }

              case ta @ TypeApply(fun, _) =>
                fun match {
                  case sel @ Select(qual, _)
                      if sel.symbol != Symbol.noSymbol &&
                        (sel.symbol.isDefDef || sel.symbol.isClassConstructor) =>
                    markHandled(sel)
                    val sym = sel.symbol
                    val tokSpan = explicitSelectNameSpan(sel).orElse(spanOf(sel))
                    val exprSpan = spanOf(ta).orElse(spanOf(sel))
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        if (sym.flags.is(Flags.Macro)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "MACRO_EXPANDED", "SCALA3_MACRO_CALL")
                        } else if (sym.flags.is(Flags.Inline)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "INLINE_EXPANDED", "SCALA3_INLINE_CALL")
                        } else {
                          buildCallable(sym, qualOpt = Some(qual), insertedApply = false).foreach { c =>
                            candidates += CallCandidate(ts, te, es, ee, ts, c)
                          }
                        }
                      case _ => ()
                    }
                    traverseTree(qual)(owner)

                  case id @ Ident(_)
                      if id.symbol != Symbol.noSymbol &&
                        (id.symbol.isDefDef || id.symbol.isClassConstructor) =>
                    markHandled(id)
                    val sym = id.symbol
                    val tokSpan = spanOf(id)
                    val exprSpan = spanOf(ta).orElse(tokSpan)
                    (tokSpan, exprSpan) match {
                      case (Some((ts, te)), Some((es, ee))) =>
                        if (sym.flags.is(Flags.Macro)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "MACRO_EXPANDED", "SCALA3_MACRO_CALL")
                        } else if (sym.flags.is(Flags.Inline)) {
                          inlineds += InlinedSpan(ts, te, es, ee, "INLINE_EXPANDED", "SCALA3_INLINE_CALL")
                        } else {
                          buildCallable(sym, qualOpt = None, insertedApply = false).foreach { c =>
                            candidates += CallCandidate(ts, te, es, ee, ts, c)
                          }
                        }
                      case _ => ()
                    }

                  case _ =>
                    super.traverseTree(tree)(owner)
                }

              case sel @ Select(qual, _)
                  if !insertedApplyQualifiers.containsKey(sel.asInstanceOf[AnyRef]) &&
                    sel.symbol != Symbol.noSymbol &&
                    sel.symbol.isDefDef && !sel.symbol.isClassConstructor =>
                val sym = sel.symbol
                val tokSpan = explicitSelectNameSpan(sel)
                val exprSpan = spanOf(sel)
                (tokSpan, exprSpan) match {
                  case (Some((ts, te)), Some((es, ee))) =>
                    if (sym.flags.is(Flags.Macro)) {
                      inlineds += InlinedSpan(ts, te, es, ee, "MACRO_EXPANDED", "SCALA3_MACRO_CALL")
                    } else if (sym.flags.is(Flags.Inline)) {
                      inlineds += InlinedSpan(ts, te, es, ee, "INLINE_EXPANDED", "SCALA3_INLINE_CALL")
                    } else {
                      buildCallable(sym, qualOpt = Some(qual), insertedApply = false).foreach { c =>
                        candidates += CallCandidate(ts, te, es, ee, ts, c)
                      }
                    }
                  case _ => ()
                }
                traverseTree(qual)(owner)

              case id @ Ident(_)
                  if !insertedApplyQualifiers.containsKey(id.asInstanceOf[AnyRef]) &&
                    id.symbol != Symbol.noSymbol &&
                    id.symbol.isDefDef && !id.symbol.isClassConstructor =>
                val sym = id.symbol
                spanOf(id).foreach { case (ts, te) =>
                  if (sym.flags.is(Flags.Macro)) {
                    inlineds += InlinedSpan(ts, te, ts, te, "MACRO_EXPANDED", "SCALA3_MACRO_CALL")
                  } else if (sym.flags.is(Flags.Inline)) {
                    inlineds += InlinedSpan(ts, te, ts, te, "INLINE_EXPANDED", "SCALA3_INLINE_CALL")
                  } else {
                    buildCallable(sym, qualOpt = None, insertedApply = false).foreach { c =>
                      candidates += CallCandidate(ts, te, ts, te, ts, c)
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

    val driver = new Driver {
      override protected def newCompiler(using Context): Compiler =
        new TASTYCompiler {
          override def phases: List[List[Phase]] =
            List(List(new ReadTasty), List(inspectionPhase))
        }
    }

    val cpEntries = (req.outputRoot :: req.classpath).filter(_.nonEmpty).distinct
    val args = Array("-from-tasty", "-classpath", cpEntries.mkString(File.pathSeparator)) ++ req.tastyFiles.toArray
    val reporter = new StoreReporter(null, false)
    driver.process(args, reporter, null)

    if (timedOut) {
      errorResponseJson("TIMEOUT", "TASTY_INSPECTION_TIMEOUT")
    } else if (boundExceeded) {
      errorResponseJson("UNAVAILABLE", "DOCUMENT_FACT_BOUND")
    } else if (staleProduct) {
      errorResponseJson("AMBIGUOUS_TREE", "STALE_TASTY_SPAN")
    } else if (unitsInspected == 0 || reporter.hasErrors) {
      val msg =
        if (reporter.hasErrors) "TASTY_READ_ERROR"
        else "NO_TASTY_UNITS_LOADED"
      errorResponseJson("UNAVAILABLE", msg)
    } else {
      renderResultsJson(req.positions, lineStarts, code.length, candidates, inlineds)
    }
  }

  private def safeAssociatedFile(sym: Symbols.Symbol)(using Context): Option[AbstractFile] =
    if (sym == null || !sym.exists) None
    else
      try {
        val af = sym.associatedFile
        if (af != null && af != NoAbstractFile && af.path != null && af.path.nonEmpty) Some(af)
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

    af.underlyingSource match {
      case Some(src) if src.path != null && src.path.endsWith(".jar") =>
        val container =
          Option(src.file).map(_.getAbsolutePath).getOrElse(src.path).replace('\\', '/')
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
      val entry = rawPath.substring(jarParenIdx + 5, rawPath.length - 1).stripPrefix("/")
      val kind =
        if (isBootclasspathJar(container)) "BOOTCLASSPATH_OR_JDK"
        else if (platform == "js" && entry.endsWith(".sjsir")) "SCALAJS_IR"
        else "DEPENDENCY_JAR"
      return (kind, Some(container), Some(entry), None)
    }

    val jarBangIdx = rawPath.indexOf(".jar!/")
    if (jarBangIdx > 0) {
      val container =
        rawPath.substring(0, jarBangIdx + 4).stripPrefix("jar:file:").stripPrefix("file:")
      val entry = rawPath.substring(jarBangIdx + 6).stripPrefix("/")
      val kind =
        if (isBootclasspathJar(container)) "BOOTCLASSPATH_OR_JDK"
        else if (platform == "js" && entry.endsWith(".sjsir")) "SCALAJS_IR"
        else "DEPENDENCY_JAR"
      return (kind, Some(container), Some(entry), None)
    }

    val absPath =
      Option(af.file).map(_.getAbsolutePath.replace('\\', '/')).getOrElse(rawPath)
    val normWs = workspaceRoot.replace('\\', '/').stripSuffix("/")
    if (absPath.endsWith(".scala") || absPath.endsWith(".java")) {
      val rel =
        if (normWs.nonEmpty && absPath.startsWith(normWs + "/")) absPath.substring(normWs.length + 1)
        else absPath
      ("WORKSPACE_FILE", None, Some(rel), None)
    } else if (absPath.endsWith(".class") || absPath.endsWith(".tasty")) {
      workspaceClassDirs.find(dir => dir.nonEmpty && absPath.startsWith(dir + "/")) match {
        case Some(dir) =>
          ("WORKSPACE_CLASS_DIR", Some(dir), Some(absPath.substring(dir.length + 1)), None)
        case None =>
          ("WORKSPACE_CLASS_DIR", None, Some(absPath), None)
      }
    } else if (absPath.endsWith(".sjsir")) {
      ("SCALAJS_IR", None, Some(absPath), None)
    } else {
      ("UNKNOWN", None, Some(absPath), None)
    }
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

  private def extractJarEntryPath(rawPath: String, container: String): String = {
    val jarParenIdx = rawPath.indexOf(".jar(")
    if (jarParenIdx > 0 && rawPath.endsWith(")")) {
      rawPath.substring(jarParenIdx + 5, rawPath.length - 1).stripPrefix("/")
    } else if (rawPath.startsWith(container)) {
      rawPath.stripPrefix(container).stripPrefix("!").stripPrefix("/").stripPrefix("(").stripSuffix(")")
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
        if (ver.nonEmpty && ver.forall(_.isDigit)) Some(entry.substring(0, slash + 1))
        else None
      } else None
    }
  }

  private def jarEntryExists(jarPath: String, entryPath: String): Boolean = {
    var zf: ZipFile = null
    try {
      zf = new ZipFile(jarPath)
      zf.getEntry(entryPath) != null
    } catch {
      case _: Throwable => false
    } finally {
      if (zf != null) {
        try zf.close()
        catch { case _: Throwable => () }
      }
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
    if (originKind != "DEPENDENCY_JAR" && originKind != "WORKSPACE_CLASS_DIR") return entryOpt
    (binaryOwner, entryOpt) match {
      case (Some(bin), Some(entry)) if bin.nonEmpty && entry.endsWith(".tasty") =>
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
      case (Some(bin), Some(entry)) if bin.nonEmpty && entry.endsWith(".class") =>
        val baseClassEntry = s"$bin.class"
        val mrPrefixOpt = metaInfVersionPrefix(entry)
        val alreadyMatches =
          entry == baseClassEntry || mrPrefixOpt.exists(p => entry == s"$p$baseClassEntry")
        if (alreadyMatches) entryOpt
        else if (originKind == "DEPENDENCY_JAR") {
          containerOpt match {
            case Some(jarPath) =>
              val versionedOpt = mrPrefixOpt.map(p => s"$p$baseClassEntry")
              if (versionedOpt.exists(v => jarHasEntry(jarPath, v))) versionedOpt
              else if (jarHasEntry(jarPath, baseClassEntry)) Some(baseClassEntry)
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

  private def offsetToLspPos(offset: Int, lineStarts: Array[Int], codeLength: Int): LspPos = {
    val clamped = math.max(0, math.min(offset, codeLength))
    val found = java.util.Arrays.binarySearch(lineStarts, clamped)
    val line = if (found >= 0) found else -found - 2
    LspPos(line, clamped - lineStarts(line))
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
      appendPositionResult(sb, reqPos, lineStarts, codeLength, candidates, inlineds)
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
        writePosResult(sb, reqPos, "UNAVAILABLE", Some("POSITION_OUT_OF_RANGE"), None, None, None, lineStarts, codeLength)
      case Some(offset) =>
        val tokInl = inlineds.filter(m => offset >= m.tokenStart && offset < m.tokenEnd)
        if (tokInl.nonEmpty) {
          val best = tokInl.minBy(m => (m.tokenEnd - m.tokenStart, m.exprEnd - m.exprStart))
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
            val narrowest = matches.filter(c => (c.tokenEnd - c.tokenStart) == minWidth)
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
            val encInl = inlineds.filter(m => offset >= m.exprStart && offset < m.exprEnd)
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
              writePosResult(sb, reqPos, "UNAVAILABLE", Some("NO_CALLSITE_AT_POSITION"), None, None, None, lineStarts, codeLength)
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
      case Some((s, e)) => writeRange(sb, offsetToLspPos(s, lineStarts, codeLength), offsetToLspPos(e, lineStarts, codeLength))
      case None => sb.append("null")
    }
    sb.append(",\"expressionRange\":")
    exprRange match {
      case Some((s, e)) => writeRange(sb, offsetToLspPos(s, lineStarts, codeLength), offsetToLspPos(e, lineStarts, codeLength))
      case None => sb.append("null")
    }
    sb.append(",\"selectedCallable\":")
    callable match {
      case Some(c) => writeCallable(sb, c)
      case None => sb.append("null")
    }
    sb.append('}')
  }

  private def writeCallable(sb: java.lang.StringBuilder, c: SelectedCallableData): Unit = {
    sb.append("{\"semanticdbSymbol\":"); writeStr(sb, c.semanticdbSymbol)
    sb.append(",\"ownerSymbol\":"); writeStr(sb, c.ownerSymbol)
    sb.append(",\"binaryOwner\":"); writeOptStr(sb, c.binaryOwner)
    sb.append(",\"memberName\":"); writeStr(sb, c.memberName)
    sb.append(",\"erasedJvmDescriptor\":"); writeOptStr(sb, c.erasedJvmDescriptor)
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
    sb.append("{\"line\":").append(p.line).append(",\"character\":").append(p.character).append('}')

  private def writeRange(sb: java.lang.StringBuilder, s: LspPos, e: LspPos): Unit = {
    sb.append("{\"start\":"); writePos(sb, s); sb.append(",\"end\":"); writePos(sb, e); sb.append('}')
  }

  private def writeOptStr(sb: java.lang.StringBuilder, opt: Option[String]): Unit =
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
      if (idx >= src.length) throw new IllegalArgumentException("Unexpected EOF")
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
        if (src.charAt(idx) != ':') throw new IllegalArgumentException("Expected ':'")
        idx += 1
        val v = parseValue()
        m.put(k, v)
        skipWs()
        src.charAt(idx) match {
          case ',' => idx += 1
          case '}' => idx += 1; done = true
          case c => throw new IllegalArgumentException(s"Unexpected char '$c' in object")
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
          case c => throw new IllegalArgumentException(s"Unexpected char '$c' in array")
        }
      }
      buf.toList
    }

    private def parseStr(): String = {
      if (src.charAt(idx) != '"') throw new IllegalArgumentException("Expected '\"'")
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
      while (idx < src.length && src.charAt(idx) >= '0' && src.charAt(idx) <= '9') idx += 1
      src.substring(start, idx).toLong
    }
  }

  private def parseRequest(json: String): Request = {
    val obj = new MiniJson(json).parseValue().asInstanceOf[Map[String, Any]]
    def str(k: String): String = Option(obj.getOrElse(k, null)).map(_.toString).getOrElse("")
    def strList(k: String): List[String] =
      obj.getOrElse(k, Nil).asInstanceOf[List[Any]].map(_.toString)
    val positions = obj.getOrElse("positions", Nil).asInstanceOf[List[Any]].map { elem =>
      val m = elem.asInstanceOf[Map[String, Any]]
      LspPos(m("line").asInstanceOf[Long].toInt, m("character").asInstanceOf[Long].toInt)
    }
    val timeoutMs = obj.get("timeoutMs").map(_.asInstanceOf[Long]).getOrElse(30000L)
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
}
