package scala.meta.internal.metals

import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.Promise

import scala.meta.internal.metals.MetalsEnrichments.*
import scala.meta.internal.metals.clients.language.MetalsLanguageClient
import scala.meta.internal.metals.clients.language.MetalsStatusParams
import scala.meta.internal.metals.clients.language.StatusType
import scala.meta.internal.tvp.MetalsCommand
import scala.meta.io.AbsolutePath
import scala.meta.pc.reports.Report

import ch.epfl.scala.bsp4j.BuildTargetIdentifier

class ModuleStatus(
    client: MetalsLanguageClient,
    focusedPath: () => Option[AbsolutePath],
    serviceForPath: AbsolutePath => ModulesService,
    icons: Icons,
) extends ReportTracker {

  // Compiler exceptions can retain an entire interactive context. The
  // status bar only needs counts. The doctor reads the saved reports.
  private val reportCounts =
    new ConcurrentHashMap[BuildTargetIdentifier, Integer]()

  def onFinishCompileBuildTarget(
      compiled: BuildTargetIdentifier
  ): Option[Unit] = {
    for {
      path <- focusedPath()
      handler = serviceForPath(path)
      buildTarget <- handler.buildTargets.inverseSources(path)
      info <- handler.buildTargets.info(buildTarget)
      if info.getDependencies().contains(compiled)
    } yield refresh()
  }

  def refresh(): Unit = {
    focusedPath() match {
      case None => client.metalsStatus(ModuleStatus.clear())
      case Some(path) =>
        val handler = serviceForPath(path)
        val inferredBuildTarget = for {
          buildTargetId <- handler.buildTargets.inverseSources(path)
          buildTarget <- handler.buildTargets.jvmTarget(buildTargetId)
        } yield buildTarget

        inferredBuildTarget match {
          case None if !handler.buildServerPromise.isCompleted =>
            client.metalsStatus(ModuleStatus.importing())
          case None =>
            client.metalsStatus(ModuleStatus.noBuildTarget(icons))
          case Some(buildTarget) =>
            handler.diagnostics
              .upstreamTargetsWithCompilationErrors(buildTarget.id)
              .flatMap(handler.buildTargets.jvmTarget(_))
              .headOption match {
              case Some(buildTargetWithError) =>
                client.metalsStatus(
                  ModuleStatus.upstreamCompilatonIssues(
                    buildTarget.displayName,
                    buildTargetWithError.displayName,
                    icons,
                  )
                )
              case None =>
                reportCounts.getOrDefault(buildTarget.id, 0).intValue() match {
                  case 0 =>
                    client.metalsStatus(
                      ModuleStatus.ok(buildTarget.displayName, icons)
                    )
                  case count =>
                    client.metalsStatus(
                      ModuleStatus.warnings(
                        buildTarget.displayName,
                        buildTarget.id,
                        count,
                        icons,
                      )
                    )
                }
            }
        }
    }
  }

  override def reportCreated(report: Report): Unit = {
    for {
      path <- report.path.asScala
      absPath = path.toAbsolutePath
      buildTarget <- serviceForPath(absPath).buildTargets.inverseSources(
        absPath
      )
    } yield {
      reportCounts.merge(
        buildTarget,
        1,
        (count, _) => if (count == Integer.MAX_VALUE) count else count + 1,
      )
      if (focusedPath().contains(absPath)) refresh()
    }
  }

  def clearReports(id: BuildTargetIdentifier): Unit = {
    if (reportCounts.remove(id) != null) {
      refresh()
    }
  }

}

object ModuleStatus {
  def clear(): MetalsStatusParams =
    MetalsStatusParams(
      "",
      "info",
      show = false,
    ).withStatusType(StatusType.module)

  def importing(): MetalsStatusParams =
    MetalsStatusParams(
      s"importing...",
      "info",
      show = true,
    ).withStatusType(StatusType.module)

  def ok(buildTargetName: String, icons: Icons): MetalsStatusParams =
    MetalsStatusParams(
      s"$buildTargetName ${icons.check}",
      "info",
      show = true,
      tooltip = s"No errors for the build target.",
      command = ServerCommands.RunDoctor.id,
      commandTooltip = "Open doctor.",
    ).withStatusType(StatusType.module)

  def warnings(
      buildTargetName: String,
      id: BuildTargetIdentifier,
      errorsNumber: Int,
      icons: Icons,
  ): MetalsStatusParams =
    MetalsStatusParams(
      s"$buildTargetName ($errorsNumber) ${icons.alert}",
      "warn",
      show = true,
      tooltip = s"$errorsNumber new error reports for the file.",
      metalsCommand = MetalsCommand(
        s"Show error reports for $buildTargetName",
        ServerCommands.ShowReportsForBuildTarget.id,
        s"Show error reports for $buildTargetName",
        Array(id.getUri()),
      ),
      commandTooltip = "Show error reports.",
    ).withStatusType(StatusType.module)

  def upstreamCompilatonIssues(
      buildTargetName: String,
      buildTargetWithErrorName: String,
      icons: Icons,
  ): MetalsStatusParams =
    MetalsStatusParams(
      s"$buildTargetName ($buildTargetWithErrorName ${icons.error})",
      "error",
      show = true,
      tooltip =
        s"Upstream module `$buildTargetWithErrorName` has compiler errors.",
    ).withStatusType(StatusType.module)

  def noBuildTarget(
      icons: Icons
  ): MetalsStatusParams =
    MetalsStatusParams(
      s"no target ${icons.error}",
      "error",
      show = true,
      tooltip = "No build target for file found.",
      command = ServerCommands.ModuleStatusBarClicked.id,
      commandTooltip = "Open doctor.",
    ).withStatusType(StatusType.module)
}

trait ModulesService {
  def buildTargets: BuildTargets
  def folder: AbsolutePath
  def buildServerPromise: Promise[Unit]
  def compilers: Compilers
  def diagnostics: Diagnostics
}
