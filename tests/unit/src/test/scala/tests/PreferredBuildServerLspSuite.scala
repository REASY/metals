package tests

import scala.meta.internal.metals.ServerCommands
import scala.meta.internal.metals.config.UserConfiguration

import bill.Bill

class PreferredBuildServerLspSuite extends BaseLspSuite("preferred-bsp") {
  override def userConfig: UserConfiguration =
    super.userConfig.copy(preferredBuildServer = Some("mill-bsp"))

  test("installed-server-before-implicit-bloop") {
    cleanWorkspace()
    Bill.installWorkspace(workspace, "mill-bsp")
    // Legacy Mill can export to Bloop as well as serving native BSP.
    for {
      _ <- initialize(
        """/build.sc
          |import mill._
          |/.mill-version
          |0.12.17
          |""".stripMargin
      )
      _ <- server.executeCommand(ServerCommands.ConnectBuildServer)
    } yield assertConnectedToBuildServer("mill-bsp")
  }
}
