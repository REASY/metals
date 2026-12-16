package tests

import scala.meta.internal.metals.MetalsEnrichments.*
import scala.meta.internal.metals.SemanticdbTextDocumentsParams

class ScalaCallableEvidenceLspSuite
    extends BaseLspSuite("scala-callable-quoted-owner") {
  testLSP("quoted-cross-file-generated-and-authored-selections-stay-distinct") {
    cleanWorkspace()
    val owner = "a/src/main/scala/fixture/Headers.scala"
    val caller = "a/src/main/scala/fixture/Caller.scala"
    for {
      _ <- initialize(
        s"""|/metals.json
            |{"a":{"scalaVersion":"2.13.18"}}
            |/$owner
            |package fixture
            |final case class `Good-Entry`(values: Seq[String])
            |object `Good-Entry` {
            |  def apply(value: String): `Good-Entry` = new `Good-Entry`(Seq(value))
            |}
            |final case class `Other-Entry`(allow: Boolean)
            |/$caller
            |package fixture
            |object Caller {
            |  val generated = `Good-Entry`(Seq("x"))
            |  val authored = `Good-Entry`("x")
            |  val qualified = fixture.`Good-Entry`(Seq("y"))
            |  val other = `Other-Entry`(true)
            |}
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus(caller)
      callerPath = server.toPath(caller)
      ownerPath = server.toPath(owner)
      callerBefore = callerPath.readText
      ownerBefore = ownerPath.readText
      uris = List(callerPath.toURI.toString, ownerPath.toURI.toString)
      result <- server.fullServer
        .scalaCallableEvidence(
          SemanticdbTextDocumentsParams(uris.asJava)
        )
        .asScala
      reversed <- server.fullServer
        .scalaCallableEvidence(
          SemanticdbTextDocumentsParams(uris.reverse.asJava)
        )
        .asScala
      _ <- server.didOpen(owner)
      reloaded <- server.fullServer
        .scalaCallableEvidence(
          SemanticdbTextDocumentsParams(uris.asJava)
        )
        .asScala
    } yield {
      sys.env.get("CODEHOP_QUOTED_CALLABLE_FIXTURE_OUT").foreach { output =>
        java.nio.file.Files.writeString(
          java.nio.file.Paths.get(output),
          new com.google.gson.Gson().toJson(result),
          java.nio.file.StandardOpenOption.CREATE_NEW,
        )
      }
      assertEquals(result.status, "AVAILABLE")
      assertEquals(result.schemaVersion, "metals-scala-callable-evidence.v2")
      val documents = result.documents.asScala.toSeq
      assertEquals(documents.size, 2)
      assert(
        documents.forall(_.status == "AVAILABLE"),
        clues(documents.map(d => (d.status, d.reason))),
      )
      assert(documents.forall(_.md5.nonEmpty))
      val callerDocument =
        documents.find(_.uri == callerPath.toURI.toString).get
      val selections = callerDocument.selections.asScala
        .filter(_.symbol.startsWith("fixture/`"))
        .sortBy(_.range.getStart.getLine)
      assertEquals(selections.size, 4)
      assertEquals(selections(0).symbol, selections(2).symbol)
      assertNotEquals(selections(0).symbol, selections(1).symbol)
      assert(selections(0).symbol.startsWith("fixture/`Good-Entry`.apply("))
      assert(selections(3).symbol.startsWith("fixture/`Other-Entry`.apply("))
      val signatures = documents.flatMap(_.callables.asScala)
      for (selection <- selections) {
        val matching = signatures.filter(_.symbol == selection.symbol)
        assertEquals(matching.size, 1)
        val signature = matching.head
        assertEquals(signature.status, "AVAILABLE")
        assertEquals(signature.parameterLists.size, 1)
        assertEquals(signature.parameterLists.get(0).size, 1)
        assert(
          signature.returnType.get("symbol").getAsString.startsWith("fixture/`")
        )
      }
      val generated = signatures.find(_.symbol == selections(0).symbol).get
      val authored = signatures.find(_.symbol == selections(1).symbol).get
      assertEquals(generated.parameterLists.get(0).get(0).displayName, "values")
      assertEquals(authored.parameterLists.get(0).get(0).displayName, "value")
      val reverseSelections = reversed.documents.asScala
        .find(_.uri == callerPath.toURI.toString)
        .get
        .selections
        .asScala
        .map(_.symbol)
        .toSet
      assertEquals(
        reverseSelections,
        callerDocument.selections.asScala.map(_.symbol).toSet,
      )
      assertEquals(reloaded, result)
      assertEquals(callerPath.readText, callerBefore)
      assertEquals(ownerPath.readText, ownerBefore)
    }
  }

  testLSP("compile-targets-with-status-marks-compiled-and-serves-evidence") {
    cleanWorkspace()
    val owner = "a/src/main/scala/fixture/Headers.scala"
    val caller = "a/src/main/scala/fixture/Caller.scala"
    val second = "b/src/main/scala/fixture/Second.scala"
    for {
      _ <- initialize(
        s"""|/metals.json
            |{
            |  "a": {"scalaVersion":"2.13.18"},
            |  "b": {"scalaVersion":"2.13.18", "dependsOn": ["a"]}
            |}
            |/$owner
            |package fixture
            |final case class Entry(values: Seq[String])
            |/$caller
            |package fixture
            |object Caller {
            |  val entry = Entry(Seq("test"))
            |}
            |/$second
            |package fixture
            |object Second {
            |  val other = Caller.entry
            |}
            |""".stripMargin
      )
      targetA = server.server.buildTargets.all
        .find(_.getId.getUri.contains("?id=a"))
        .get
        .getId
      targetB = server.server.buildTargets.all
        .find(_.getId.getUri.contains("?id=b"))
        .get
        .getId
      _ = assertEquals(
        server.headServer.compilers.isTargetCompiled(targetA),
        false,
      )
      compileResult <- server.fullServer
        .compileTargetsWithStatus(
          scala.meta.internal.metals.CompileTargetsWithStatusParams(
            List(targetA, targetB).asJava,
            maxTargets = 10,
            timeoutMillis = 60000L,
          )
        )
        .asScala
      _ = assertEquals(compileResult.isIncomplete, false)
      _ = assertEquals(compileResult.targets.size(), 2)
      _ = assert(compileResult.targets.asScala.forall(_.statusCode == 1))
      _ = assertEquals(
        server.headServer.compilers.isTargetCompiled(targetA),
        true,
      )
      _ = assertEquals(
        server.headServer.compilers.isTargetCompiled(targetB),
        true,
      )
      _ = assertEquals(
        server.headServer.compilers.isTargetClosureCompiled(targetA),
        true,
      )
      _ = assertEquals(
        server.headServer.compilers.isTargetClosureCompiled(targetB),
        true,
      )
      callerPath = server.toPath(caller)
      evidenceResult <- server.fullServer
        .scalaCallableEvidence(
          SemanticdbTextDocumentsParams(List(callerPath.toURI.toString).asJava)
        )
        .asScala
      _ = assertEquals(evidenceResult.status, "AVAILABLE")
      // Invalidation when buffer differs from disk
      _ = server.buffers.put(
        callerPath,
        "package fixture\nobject Caller { val diff = 1 }",
      )
      _ <- server.headServer.compilers.didChange(callerPath)
      _ = assertEquals(
        server.headServer.compilers.isTargetCompiled(targetA),
        false,
      )
      _ = assertEquals(
        server.headServer.compilers.isTargetCompiled(targetB),
        false,
      )
    } yield ()
  }

  testLSP("compile-dependencies-isolates-failed-branches-and-reports-outputs") {
    cleanWorkspace()
    for {
      _ <- initialize(
        """|/metals.json
           |{
           | "bad": {"scalaVersion":"2.13.18"},
           | "blocked": {"scalaVersion":"2.13.18","dependsOn":["bad"]},
           | "app": {"scalaVersion":"2.13.18","dependsOn":["lib"]},
           | "lib": {"scalaVersion":"2.13.18"}
           |}
           |/bad/src/main/scala/Bad.scala
           |object Bad { val value: Int = "wrong" }
           |/blocked/src/main/scala/Blocked.scala
           |object Blocked { val value = Bad.value }
           |/lib/src/main/scala/Lib.scala
           |object Lib { def value: Int = 1 }
           |/app/src/main/scala/App.scala
           |object App { val value = Lib.value }
           |""".stripMargin
      )
      ids = server.server.buildTargets.all
        .map(_.getId)
        .map(id => id.getUri.split("id=").last -> id)
        .toMap
      result <- server.fullServer
        .compileTargetsWithStatus(
          scala.meta.internal.metals.CompileTargetsWithStatusParams(
            List(ids("blocked"), ids("app")).asJava,
            4,
            60000L,
            includeDependencies = true,
          )
        )
        .asScala
    } yield {
      val rows = result.targets.asScala.toList
      val byId = rows.map(r => r.uri -> r).toMap
      assertEquals(result.format, "codehop.metals-compile-targets.v2")
      assert(result.isIncomplete)
      assertEquals(rows.size, 4)
      val lib = byId(ids("lib").getUri)
      val app = byId(ids("app").getUri)
      assert(!lib.evidence.requested)
      assert(app.evidence.requested)
      assertEquals(app.evidence.dependencies.asScala.toList, List(lib.uri))
      assert(rows.indexOf(lib) < rows.indexOf(app))
      assertEquals(lib.reason, "COMPLETE")
      assertEquals(app.reason, "COMPLETE")
      assert(lib.evidence.output.classDirectoryPresent)
      assert(
        lib.evidence.output.classDirectory != app.evidence.output.classDirectory
      )
      assertEquals(byId(ids("bad").getUri).reason, "COMPILE_ERROR")
      val blocked = byId(ids("blocked").getUri)
      assertEquals(blocked.reason, "DEPENDENCY_FAILED")
      assert(!blocked.realCompilation)
      assert(blocked.evidence.output == null)
      val compilers = server.headServer.compilers
      assert(compilers.isTargetClosureCompiled(ids("app")))
      assert(compilers.isTargetCompiled(ids("lib")))
      assert(!compilers.isTargetCompiled(ids("bad")))
      assert(!compilers.isTargetCompiled(ids("blocked")))
    }
  }
}
