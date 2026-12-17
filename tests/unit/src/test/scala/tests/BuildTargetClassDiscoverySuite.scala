package tests

import scala.meta.internal.metals.InitializationOptions
import scala.meta.internal.metals.MetalsEnrichments.*

import bill.Bill

class DefaultBuildTargetClassDiscoverySuite
    extends BaseBuildTargetClassDiscoverySuite("discover-by-default", None)

class HeadlessBuildTargetClassDiscoverySuite
    extends BaseBuildTargetClassDiscoverySuite(
      "opt-out-preserves-targets",
      Some(false),
    )

abstract class BaseBuildTargetClassDiscoverySuite(
    label: String,
    discover: Option[Boolean],
) extends BaseLspSuite(label) {

  override protected def initializationOptions: Option[InitializationOptions] =
    Some(TestingServer.TestDefault.copy(discoverBuildTargetClasses = discover))

  test(label) {
    cleanWorkspace()
    Bill.installWorkspace(workspace)
    workspace.resolve("trace-classes").touch()
    workspace.resolve(Bill.logName).touch()
    for {
      _ <- initialize("/src/com/App.scala\nobject App")
      service = server.server
      targets = service.buildTargets.activeBuildTargetIds
      _ = assert(targets.nonEmpty)
      _ <- service.buildTargetClasses.rebuildIndex(targets)
      trace = workspace.resolve(Bill.logName).readText
      _ = assertEquals(
        trace.contains("trace: main-classes"),
        discover.getOrElse(true),
      )
      _ = assertEquals(
        trace.contains("trace: test-classes"),
        discover.getOrElse(true),
      )
      _ <- server.didOpen("src/com/App.scala")
      _ = assert(
        service.buildTargets
          .inverseSources(workspace.resolve("src/com/App.scala"))
          .nonEmpty
      )
    } yield ()
  }
}
