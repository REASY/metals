package scala.meta.internal.pc

import java.util.concurrent.CancellationException
import java.util.{List => JList}

import scala.reflect.internal.{Flags => gf}
import scala.reflect.io.VirtualDirectory
import scala.tools.nsc.Global
import scala.tools.nsc.Phase
import scala.tools.nsc.Settings
import scala.tools.nsc.reporters.StoreReporter
import scala.util.control.NonFatal

import scala.meta.internal.mtags.BuildInfo
import scala.meta.internal.semanticdb.scalac.SemanticdbOps
import scala.meta.pc.VirtualFileParams

import com.google.gson.JsonArray
import org.eclipse.lsp4j.Position

/**
 * Scala 2.13.18's interactive analyzer ignores -Ymacro-annotations. Until
 * the pinned compiler supports it, retry only failed callsite documents
 * containing a resolved macro annotation. Never install batch symbols in
 * the interactive compiler or change its diagnostics.
 */
private[pc] object MacroAnnotationRetry {
  def attempt(pc: MetalsGlobal)(
      body: pc.Tree,
      params: VirtualFileParams,
      positions: JList[Position],
      options: List[String]
  ): Option[JsonArray] = {
    if (
      BuildInfo.scalaCompilerVersion != "2.13.18" ||
      !options.contains("-Ymacro-annotations") ||
      pc.settings.usejavacp.value || pc.settings.classpath.value.isEmpty
    ) None
    else
      try {
        params.checkCanceled()
        if (!hasMacroAnnotation(pc)(body, params)) None
        else
          retrySettings(pc.settings.classpath.value, options).flatMap {
            settings =>
              val batch = new Global(settings, new StoreReporter(settings))
              try new Retry(batch, params, positions).evidence()
              finally batch.close()
          }
      } catch {
        case cancelled: CancellationException => throw cancelled
        case NonFatal(_) =>
          params.checkCanceled()
          None
      }
  }

  private def hasMacroAnnotation(pc: MetalsGlobal)(
      body: pc.Tree,
      params: VirtualFileParams
  ): Boolean = {
    var visited = 0
    val found = body.exists { tree =>
      params.checkCanceled()
      visited += 1
      if (visited > TypedCallsiteSelection.MaxVisitedNodes) true
      else
        tree match {
          case member: pc.MemberDef
              if member.symbol != null && member.symbol != pc.NoSymbol =>
            member.symbol.annotations.exists(_.atp.typeSymbol.hasFlag(gf.MACRO))
          case _ => false
        }
    }
    found && visited <= TypedCallsiteSelection.MaxVisitedNodes
  }

  private def retrySettings(
      classpath: String,
      options: List[String]
  ): Option[Settings] = {
    val settings = new Settings(_ => ())
    // The PC source index contains individual files, not scalac source
    // roots. Require the target classpath and this buffer to suffice.
    settings.classpath.value = classpath
    val (ok, residual) = settings.processArguments(options, processAll = true)
    if (
      !ok || residual.nonEmpty ||
      !settings.recreateArgs.contains("-Ymacro-annotations") ||
      settings.Ymacroexpand.value != "normal" ||
      settings.usejavacp.value || settings.classpath.value != classpath ||
      settings.sourcepath.value.nonEmpty || settings.stopBefore.value.nonEmpty ||
      settings.stopAfter.value.nonEmpty || settings.skip.value.nonEmpty
    ) None
    else {
      // CompilerPlugins filters out the SemanticDB emitter but BSP can
      // still require it. This run stops at typer and emits no SemanticDB.
      // Keep every other required plugin, including on mixed option lists.
      settings.require.value =
        settings.require.value.filterNot(_ == "semanticdb")
      settings.outputDirs.setSingleOutput(
        new VirtualDirectory("(memory)", None)
      )
      settings.stopAfter.value = List("typer")
      Some(settings)
    }
  }

  private final class Retry(
      batch: Global,
      params: VirtualFileParams,
      positions: JList[Position]
  ) extends TypedCallsiteSelection[Global](batch, params, positions) {
    private val source = new MetalsSourceFile(params)

    private object ops extends SemanticdbOps {
      val global: compiler.type = compiler
    }

    override protected def symbolId(sym: compiler.Symbol): String = {
      import ops._
      sym.toSemantic
    }

    override protected def acceptsPosition(pos: compiler.Position): Boolean =
      pos.source eq source

    // scalac focuses positions inside macro expansions. Carry the parser's
    // range through the compiler's own tree copies. Only a unique splice
    // with the original source and point can recover a lost range.
    private final class SourceRange(val pos: compiler.Position) {
      var copies = 0
    }

    private def walk(
        body: compiler.Tree
    )(visit: compiler.Tree => Unit): Unit = {
      var visited = 0
      body.foreach { tree =>
        params.checkCanceled()
        visited += 1
        if (visited > TypedCallsiteSelection.MaxVisitedNodes)
          throw new IllegalStateException("Callsite tree bound exceeded")
        visit(tree)
      }
    }

    def evidence(): Option[JsonArray] = {
      val run = new compiler.Run {
        override def informUnitStarting(
            phase: Phase,
            unit: compiler.CompilationUnit
        ): Unit = {
          params.checkCanceled()
          if (phase.name == "namer" && (unit.source eq source)) {
            walk(unit.body) { tree =>
              if (tree.pos.isRange && (tree.pos.source eq source))
                tree.updateAttachment(new SourceRange(tree.pos))
            }
          }
        }
      }
      params.checkCanceled()
      run.compileSources(List(source))
      params.checkCanceled()
      if (compiler.reporter.hasErrors) None
      else
        run.units.toList match {
          case List(unit) if unit.source eq source =>
            walk(unit.body)(
              _.attachments.get[SourceRange].foreach(_.copies += 1)
            )
            walk(unit.body) { tree =>
              tree.attachments.get[SourceRange].foreach { saved =>
                if (
                  saved.copies == 1 && !tree.pos.isRange && (tree.pos.source eq source) && saved.pos.focus == tree.pos
                )
                  tree.setPos(saved.pos)
              }
            }
            val result = matchRows(unit.body)
            if (compiler.reporter.hasErrors) None else result
          case _ => None
        }
    }
  }
}
