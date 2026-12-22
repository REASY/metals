package tests

import java.nio.file.Files
import java.util as ju

import scala.meta.internal.metals.MetalsEnrichments.*
import scala.meta.internal.metals.ScalaCallsiteSelectionDocumentRequest
import scala.meta.internal.metals.ScalaCallsiteSelectionEvidence
import scala.meta.internal.metals.ScalaCallsiteSelectionLimits
import scala.meta.internal.metals.ScalaCallsiteSelectionParams

import org.eclipse.lsp4j as l

class ScalaCallsiteSelectionLspSuite
    extends BaseLspSuite("scala-callsite-selection") {

  private def posOfToken(
      source: String,
      lineMarker: String,
      token: String,
  ): l.Position = {
    val lines = source.split("\n", -1)
    val lineIdx = lines.indexWhere(_.contains(lineMarker))
    assert(lineIdx >= 0, s"Line marker not found: $lineMarker")
    val base = lines(lineIdx).indexOf(lineMarker)
    val rel = lines(lineIdx).indexOf(token, base)
    assert(rel >= 0, s"Token '$token' not found in line: ${lines(lineIdx)}")
    new l.Position(lineIdx, rel)
  }

  testLSP("scala2-target-scoped-rpc-census-and-negative-controls") {
    cleanWorkspace()
    val lib = "a/src/main/scala/pilot/Lib.scala"
    val use = "a/src/main/scala/pilot/Use.scala"
    val useCode =
      """package pilot
        |object Use {
        |  val sb = new java.lang.StringBuilder()
        |  val a = sb.append(1)
        |  val b = sb.append("hi")
        |  val c = Exists("hi")
        |  val d = new UnitTester("abc")
        |  val e = Lib.test(1)
        |  val f = Lib.test("x")
        |}
        |""".stripMargin

    for {
      _ <- initialize(
        s"""|/metals.json
            |{"a":{"scalaVersion":"2.13.18"}}
            |/$lib
            |package pilot
            |object Lib {
            |  def test(x: Int): Int = x + 1
            |  def test(s: String): Int = s.length
            |}
            |object Exists {
            |  def apply(s: String): Boolean = s.nonEmpty
            |}
            |class UnitTester(val label: String)
            |/$use
            |$useCode
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus(use)
      usePath = server.toPath(use)
      bytes = Files.readAllBytes(usePath.toNIO)
      md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes)
      sha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes)
      targetId = server.server.buildTargets
        .inverseSources(usePath)
        .get
        .getUri
      positions = List(
        posOfToken(useCode, "sb.append(1)", "append"),
        posOfToken(useCode, "sb.append(\"hi\")", "append"),
        posOfToken(useCode, "Exists(\"hi\")", "Exists"),
        posOfToken(useCode, "new UnitTester(\"abc\")", "UnitTester"),
        posOfToken(useCode, "Lib.test(1)", "test"),
        posOfToken(useCode, "Lib.test(\"x\")", "test"),
      )
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = ju.Collections.singletonList(
              ScalaCallsiteSelectionDocumentRequest(
                uri = usePath.toURI.toString,
                md5 = md5,
                sourceSha256 = sha256,
                positions = positions.asJava,
              )
            ),
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
      badDigest <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = ju.Collections.singletonList(
              ScalaCallsiteSelectionDocumentRequest(
                uri = usePath.toURI.toString,
                md5 = "0" * 32,
                sourceSha256 = "sha256:" + ("0" * 64),
                positions = positions.asJava,
              )
            ),
            limits = null,
          )
        )
        .asScala
      badTarget <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = "file:///nonexistent?id=missing",
            documents = ju.Collections.singletonList(
              ScalaCallsiteSelectionDocumentRequest(
                uri = usePath.toURI.toString,
                md5 = md5,
                sourceSha256 = sha256,
                positions = positions.asJava,
              )
            ),
            limits = null,
          )
        )
        .asScala
      invalidFormat <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = "wrong.format",
            buildTargetId = targetId,
            documents = ju.Collections.singletonList(
              ScalaCallsiteSelectionDocumentRequest(
                uri = usePath.toURI.toString,
                md5 = md5,
                sourceSha256 = sha256,
                positions = positions.asJava,
              )
            ),
            limits = null,
          )
        )
        .asScala
    } yield {
      assertEquals(result.format, "codehop.metals-callsite-selection.v1")
      assertEquals(result.buildTargetId, targetId)
      assertEquals(result.scalaVersion, "2.13.18")
      assertEquals(result.platform, "jvm")
      assertEquals(result.producerKind, "PRESENTATION_COMPILER_TYPED_TREE")
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      assertEquals(result.documents.size(), 1)
      val doc = result.documents.get(0)
      assertEquals(doc.status, "AVAILABLE", clues(doc.reason))
      assertEquals(doc.results.size(), positions.size)
      assertEquals(
        doc.results.get(0).selectedCallable.erasedJvmDescriptor,
        "(I)Ljava/lang/StringBuilder;",
      )
      assertEquals(
        doc.results.get(1).selectedCallable.erasedJvmDescriptor,
        "(Ljava/lang/String;)Ljava/lang/StringBuilder;",
      )
      assertEquals(
        doc.results.get(2).selectedCallable.isSyntheticApply,
        true,
      )
      assertEquals(
        doc.results.get(3).selectedCallable.isConstructor,
        true,
      )
      assertEquals(
        doc.results.get(4).selectedCallable.erasedJvmDescriptor,
        "(I)I",
      )
      assertEquals(
        doc.results.get(5).selectedCallable.erasedJvmDescriptor,
        "(Ljava/lang/String;)I",
      )

      // Negative control: digest mismatch
      assertEquals(badDigest.status, "AVAILABLE")
      assertEquals(badDigest.documents.get(0).status, "UNAVAILABLE")
      assertEquals(badDigest.documents.get(0).reason, "SOURCE_DIGEST_MISMATCH")

      // Negative control: unknown target
      assertEquals(badTarget.status, "TARGET_UNAVAILABLE")

      // Negative control: invalid format
      assertEquals(invalidFormat.status, "INVALID_REQUEST")
    }
  }

  testLSP("scala3-compiled-tasty-rpc-end-to-end") {
    cleanWorkspace()
    val use = "a/src/main/scala/pilot/Use3.scala"
    val useCode =
      """package pilot
        |object Lib {
        |  def test(x: Int): Int = x + 1
        |  def test(s: String): Int = s.length
        |  inline def inc(x: Int): Int = x + 1
        |}
        |object Exists {
        |  def apply(s: String): Boolean = s.nonEmpty
        |}
        |class UnitTester(val label: String) {
        |  def this(n: Int) = this(n.toString)
        |}
        |object Use3 {
        |  val sb = new java.lang.StringBuilder()
        |  val a = sb.append(1)
        |  val b = sb.append("hi")
        |  val c = Exists("hi")
        |  val d = new UnitTester("abc")
        |  val d2 = UnitTester(42)
        |  val e = Lib.test(1)
        |  val f = Lib.test("x")
        |  val g = Lib.inc(5)
        |}
        |""".stripMargin

    for {
      _ <- initialize(
        s"""|/metals.json
            |{"a":{"scalaVersion":"3.3.9"}}
            |/$use
            |$useCode
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus(use)
      usePath = server.toPath(use)
      bytes = Files.readAllBytes(usePath.toNIO)
      md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes)
      sha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes)
      targetId = server.server.buildTargets
        .inverseSources(usePath)
        .get
        .getUri
      positions = List(
        posOfToken(useCode, "sb.append(1)", "append"),
        posOfToken(useCode, "sb.append(\"hi\")", "append"),
        posOfToken(useCode, "Exists(\"hi\")", "Exists"),
        posOfToken(useCode, "new UnitTester(\"abc\")", "UnitTester"),
        posOfToken(useCode, "UnitTester(42)", "UnitTester"),
        posOfToken(useCode, "Lib.test(1)", "test"),
        posOfToken(useCode, "Lib.test(\"x\")", "test"),
        posOfToken(useCode, "Lib.inc(5)", "inc"),
      )
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = ju.Collections.singletonList(
              ScalaCallsiteSelectionDocumentRequest(
                uri = usePath.toURI.toString,
                md5 = md5,
                sourceSha256 = sha256,
                positions = positions.asJava,
              )
            ),
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.format, "codehop.metals-callsite-selection.v1")
      assertEquals(result.buildTargetId, targetId)
      assertEquals(result.scalaVersion, "3.3.9")
      assertEquals(result.platform, "jvm")
      assertEquals(result.producerKind, "COMPILED_TYPED_TREE")
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      val doc = result.documents.get(0)
      assertEquals(doc.status, "AVAILABLE", clues(doc.reason))
      assert(doc.compilerProduct != null)
      assertEquals(doc.compilerProduct.compilerVersion, "3.3.9")
      assert(
        doc.compilerProduct.productPaths.asScala.contains("pilot/Use3.tasty")
      )
      assertEquals(doc.results.size(), positions.size)
      assertEquals(
        doc.results.get(0).selectedCallable.erasedJvmDescriptor,
        "(I)Ljava/lang/StringBuilder;",
      )
      assertEquals(
        doc.results.get(1).selectedCallable.erasedJvmDescriptor,
        "(Ljava/lang/String;)Ljava/lang/StringBuilder;",
      )
      assertEquals(doc.results.get(2).selectedCallable.isSyntheticApply, true)
      assertEquals(doc.results.get(3).selectedCallable.isConstructor, true)
      assertEquals(
        doc.results.get(4).selectedCallable.erasedJvmDescriptor,
        "(I)V",
      )
      assertEquals(
        doc.results.get(5).selectedCallable.erasedJvmDescriptor,
        "(I)I",
      )
      assertEquals(
        doc.results.get(6).selectedCallable.erasedJvmDescriptor,
        "(Ljava/lang/String;)I",
      )
      assertEquals(doc.results.get(7).status, "INLINE_EXPANDED")
    }
  }

  testLSP("scala3-compiled-tasty-batch-rpc-mixed-ready-and-failed-docs") {
    cleanWorkspace()
    val first = "a/src/main/scala/pilot/First.scala"
    val mid = "a/src/main/scala/pilot/MidBadDigest.scala"
    val second = "a/src/main/scala/pilot/Second.scala"
    val firstCode =
      """package pilot
        |object FirstLib {
        |  def add(x: Int, y: Int): Int = x + y
        |}
        |object FirstUse {
        |  val sb = new java.lang.StringBuilder()
        |  val a = sb.append(42)
        |  val b = FirstLib.add(1, 2)
        |}
        |""".stripMargin
    val midCode =
      """package pilot
        |object MidBadDigest {
        |  val v = FirstLib.add(3, 4)
        |}
        |""".stripMargin
    val secondCode =
      """package pilot
        |class SecondBox(val s: String)
        |object SecondUse {
        |  val x = FirstLib.add(10, 20)
        |  val y = new SecondBox("ok")
        |}
        |""".stripMargin

    for {
      _ <- initialize(
        s"""|/metals.json
            |{"a":{"scalaVersion":"3.3.9"}}
            |/$first
            |$firstCode
            |/$mid
            |$midCode
            |/$second
            |$secondCode
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus(second)
      firstPath = server.toPath(first)
      midPath = server.toPath(mid)
      secondPath = server.toPath(second)
      firstBytes = Files.readAllBytes(firstPath.toNIO)
      secondBytes = Files.readAllBytes(secondPath.toNIO)
      firstMd5 = ScalaCallsiteSelectionEvidence.md5Hex(firstBytes)
      firstSha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(firstBytes)
      secondMd5 = ScalaCallsiteSelectionEvidence.md5Hex(secondBytes)
      secondSha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(secondBytes)
      targetId = server.server.buildTargets
        .inverseSources(firstPath)
        .get
        .getUri
      firstPositions = List(
        posOfToken(firstCode, "sb.append(42)", "append"),
        posOfToken(firstCode, "FirstLib.add(1, 2)", "add"),
      )
      midPositions = List(
        posOfToken(midCode, "FirstLib.add(3, 4)", "add")
      )
      secondPositions = List(
        posOfToken(secondCode, "FirstLib.add(10, 20)", "add"),
        posOfToken(secondCode, "new SecondBox(\"ok\")", "SecondBox"),
      )
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = List(
              ScalaCallsiteSelectionDocumentRequest(
                uri = firstPath.toURI.toString,
                md5 = firstMd5,
                sourceSha256 = firstSha256,
                positions = firstPositions.asJava,
              ),
              ScalaCallsiteSelectionDocumentRequest(
                uri = midPath.toURI.toString,
                md5 = "0" * 32,
                sourceSha256 = "sha256:" + ("0" * 64),
                positions = midPositions.asJava,
              ),
              ScalaCallsiteSelectionDocumentRequest(
                uri = secondPath.toURI.toString,
                md5 = secondMd5,
                sourceSha256 = secondSha256,
                positions = secondPositions.asJava,
              ),
            ).asJava,
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      assertEquals(result.producerKind, "COMPILED_TYPED_TREE")
      assertEquals(result.documents.size(), 3)

      // Exact original request order preserved: [Ready, Failed, Ready]
      val d0 = result.documents.get(0)
      assertEquals(d0.uri, firstPath.toURI.toString)
      assertEquals(d0.status, "AVAILABLE", clues(d0.reason))
      assertEquals(d0.results.size(), 2)
      assertEquals(
        d0.results.get(0).selectedCallable.erasedJvmDescriptor,
        "(I)Ljava/lang/StringBuilder;",
      )
      assertEquals(
        d0.results.get(1).selectedCallable.binaryOwner,
        "pilot/FirstLib$",
      )
      assertEquals(
        d0.results.get(1).selectedCallable.erasedJvmDescriptor,
        "(II)I",
      )

      val d1 = result.documents.get(1)
      assertEquals(d1.uri, midPath.toURI.toString)
      assertEquals(d1.status, "UNAVAILABLE")
      assertEquals(d1.reason, "SOURCE_DIGEST_MISMATCH")

      val d2 = result.documents.get(2)
      assertEquals(d2.uri, secondPath.toURI.toString)
      assertEquals(d2.status, "AVAILABLE", clues(d2.reason))
      assertEquals(d2.results.size(), 2)
      assertEquals(
        d2.results.get(0).selectedCallable.binaryOwner,
        "pilot/FirstLib$",
      )
      assertEquals(
        d2.results.get(0).selectedCallable.erasedJvmDescriptor,
        "(II)I",
      )
      assertEquals(d2.results.get(1).selectedCallable.isConstructor, true)
      assertEquals(
        d2.results.get(1).selectedCallable.binaryOwner,
        "pilot/SecondBox",
      )
    }
  }

  testLSP("scala2-default-args-and-ordinary-def-synthetic-apply") {
    cleanWorkspace()
    val use = "a/src/main/scala/pilot/Scala2A2.scala"
    val useCode =
      """package pilot
        |final class BoxFactory[A] {
        |  def apply(x: A): List[A] = List(x)
        |}
        |final class Box(val x: Int)
        |object Box {
        |  def apply(x: Int): Box = new Box(x)
        |}
        |object Helper {
        |  def greet(x: Int, y: Int = 1): Int = x + y
        |  def greetGen[A](x: A, label: String = "ok"): A = x
        |  def make[A]: BoxFactory[A] = new BoxFactory[A]
        |  def plainMake: BoxFactory[Int] = new BoxFactory[Int]
        |}
        |object Scala2A2 {
        |  def greet(x: Int, y: Int = 1): Int = x + y
        |  def make[A]: BoxFactory[A] = new BoxFactory[A]
        |  val fn: Int => Int = (x: Int) => x + 1
        |  def runFn(f: Int => Int): Int = f(1)
        |  val d1 = greet(42)
        |  val d2 = Helper.greet(42)
        |  val d3 = Helper.greetGen(42)
        |  val m1 = make[Int](1)
        |  val m2 = Helper.make[Int](1)
        |  val m3 = Helper.plainMake(1)
        |  val p1 = List(1, 2)
        |  val p2 = Vector()
        |  val p3 = Box(1)
        |  val p4 = fn(1)
        |}
        |""".stripMargin

    for {
      _ <- initialize(
        s"""|/metals.json
            |{"a":{"scalaVersion":"2.13.18"}}
            |/$use
            |$useCode
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus(use)
      usePath = server.toPath(use)
      bytes = Files.readAllBytes(usePath.toNIO)
      md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes)
      sha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes)
      targetId = server.server.buildTargets
        .inverseSources(usePath)
        .get
        .getUri
      positions = List(
        posOfToken(useCode, "val d1 = greet(42)", "greet"),
        posOfToken(useCode, "val d2 = Helper.greet(42)", "greet"),
        posOfToken(useCode, "val d3 = Helper.greetGen(42)", "greetGen"),
        posOfToken(useCode, "val m1 = make[Int](1)", "make"),
        posOfToken(useCode, "val m2 = Helper.make[Int](1)", "make"),
        posOfToken(useCode, "val m3 = Helper.plainMake(1)", "plainMake"),
        posOfToken(useCode, "val p1 = List(1, 2)", "List"),
        posOfToken(useCode, "val p2 = Vector()", "Vector"),
        posOfToken(useCode, "val p3 = Box(1)", "Box"),
        posOfToken(useCode, "val p4 = fn(1)", "fn"),
        posOfToken(useCode, "def runFn(f: Int => Int): Int = f(1)", "f(1)"),
      )
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = ju.Collections.singletonList(
              ScalaCallsiteSelectionDocumentRequest(
                uri = usePath.toURI.toString,
                md5 = md5,
                sourceSha256 = sha256,
                positions = positions.asJava,
              )
            ),
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      val doc = result.documents.get(0)
      assertEquals(doc.status, "AVAILABLE", clues(doc.reason))
      assertEquals(doc.results.size(), positions.size)

      // Default-argument calls resolve cleanly (not MULTIPLE_SELECTED_CALLABLES)
      assertEquals(
        doc.results.get(0).status,
        "AVAILABLE",
        clues(doc.results.get(0)),
      )
      assertEquals(doc.results.get(0).selectedCallable.memberName, "greet")
      assertEquals(
        doc.results.get(1).status,
        "AVAILABLE",
        clues(doc.results.get(1)),
      )
      assertEquals(doc.results.get(1).selectedCallable.memberName, "greet")
      assertEquals(
        doc.results.get(2).status,
        "AVAILABLE",
        clues(doc.results.get(2)),
      )
      assertEquals(doc.results.get(2).selectedCallable.memberName, "greetGen")

      // Ordinary def returning a callable resolves to the def (not AMBIGUOUS)
      assertEquals(
        doc.results.get(3).status,
        "AVAILABLE",
        clues(doc.results.get(3)),
      )
      assertEquals(doc.results.get(3).selectedCallable.memberName, "make")
      assertEquals(
        doc.results.get(4).status,
        "AVAILABLE",
        clues(doc.results.get(4)),
      )
      assertEquals(doc.results.get(4).selectedCallable.memberName, "make")
      assertEquals(
        doc.results.get(5).status,
        "AVAILABLE",
        clues(doc.results.get(5)),
      )
      assertEquals(doc.results.get(5).selectedCallable.memberName, "plainMake")

      // Positive controls: package-object val aliases, companion objects, and val/param functions still resolve to apply
      assertEquals(
        doc.results.get(6).status,
        "AVAILABLE",
        clues(doc.results.get(6)),
      )
      assertEquals(doc.results.get(6).selectedCallable.memberName, "apply")
      assertEquals(doc.results.get(6).selectedCallable.isSyntheticApply, true)
      assertEquals(
        doc.results.get(7).status,
        "AVAILABLE",
        clues(doc.results.get(7)),
      )
      assertEquals(doc.results.get(7).selectedCallable.memberName, "apply")
      assertEquals(doc.results.get(7).selectedCallable.isSyntheticApply, true)
      assertEquals(
        doc.results.get(8).status,
        "AVAILABLE",
        clues(doc.results.get(8)),
      )
      assertEquals(doc.results.get(8).selectedCallable.memberName, "apply")
      assertEquals(doc.results.get(8).selectedCallable.isSyntheticApply, true)
      assertEquals(
        doc.results.get(8).selectedCallable.binaryOwner,
        "pilot/Box$",
      )
      assertEquals(
        doc.results.get(9).status,
        "AVAILABLE",
        clues(doc.results.get(9)),
      )
      assertEquals(doc.results.get(9).selectedCallable.memberName, "apply")
      assertEquals(doc.results.get(9).selectedCallable.isSyntheticApply, true)
      assertEquals(
        doc.results.get(9).selectedCallable.binaryOwner,
        "scala/Function1",
      )
      assertEquals(
        doc.results.get(10).status,
        "AVAILABLE",
        clues(doc.results.get(10)),
      )
      assertEquals(doc.results.get(10).selectedCallable.memberName, "apply")
      assertEquals(doc.results.get(10).selectedCallable.isSyntheticApply, true)
      assertEquals(
        doc.results.get(10).selectedCallable.binaryOwner,
        "scala/Function1",
      )
    }
  }

  testLSP("scala2-strip-fatal-warnings-preserves-real-errors") {
    cleanWorkspace()
    val warnFile = "a/src/main/scala/pilot/WarnOnly.scala"
    val errFile = "a/src/main/scala/pilot/RealError.scala"
    val warnCode =
      """package pilot
        |import scala.util.Try
        |object WarnOnly {
        |  @deprecated("old", "1.0")
        |  def legacy(x: Int): Int = x
        |  def inc(x: Int): Int = x + 1
        |  val a = legacy(1)
        |  val b = inc(2)
        |}
        |""".stripMargin
    val errCode =
      """package pilot
        |object RealError {
        |  def inc(x: Int): Int = x + 1
        |  val bad: Int = "not-an-int"
        |  val ok = inc(2)
        |}
        |""".stripMargin

    for {
      _ <- initialize(
        s"""|/metals.json
            |{
            |  "a": {
            |    "scalaVersion": "2.13.18",
            |    "scalacOptions": ["-Wunused:imports", "-deprecation", "-Xfatal-warnings", "-Werror"]
            |  }
            |}
            |/$warnFile
            |$warnCode
            |/$errFile
            |$errCode
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus(warnFile)
      warnPath = server.toPath(warnFile)
      errPath = server.toPath(errFile)
      warnBytes = Files.readAllBytes(warnPath.toNIO)
      errBytes = Files.readAllBytes(errPath.toNIO)
      targetId = server.server.buildTargets
        .inverseSources(warnPath)
        .get
        .getUri
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = List(
              ScalaCallsiteSelectionDocumentRequest(
                uri = warnPath.toURI.toString,
                md5 = ScalaCallsiteSelectionEvidence.md5Hex(warnBytes),
                sourceSha256 =
                  ScalaCallsiteSelectionEvidence.sha256Prefixed(warnBytes),
                positions = List(
                  posOfToken(warnCode, "val b = inc(2)", "inc")
                ).asJava,
              ),
              ScalaCallsiteSelectionDocumentRequest(
                uri = errPath.toURI.toString,
                md5 = ScalaCallsiteSelectionEvidence.md5Hex(errBytes),
                sourceSha256 =
                  ScalaCallsiteSelectionEvidence.sha256Prefixed(errBytes),
                positions = List(
                  posOfToken(errCode, "val ok = inc(2)", "inc")
                ).asJava,
              ),
            ).asJava,
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      assertEquals(result.documents.size(), 2)

      val warnDoc = result.documents.get(0)
      assertEquals(warnDoc.status, "AVAILABLE", clues(warnDoc.reason))
      assertEquals(warnDoc.results.size(), 1)
      assertEquals(warnDoc.results.get(0).status, "AVAILABLE")
      assertEquals(warnDoc.results.get(0).selectedCallable.memberName, "inc")

      val errDoc = result.documents.get(1)
      assertEquals(errDoc.status, "DOCUMENT_DIAGNOSTICS", clues(errDoc.reason))
      assertEquals(errDoc.reason, "COMPILER_ERROR")
    }
  }

  test("scala2-refined-type-receiver-unwraps-parent") {
    cleanWorkspace()
    val code =
      """|package demo
         |
         |trait Ops[A] {
         |  type Out
         |  def run(): Int = 1
         |}
         |
         |object Ops {
         |  def toOps[A](a: A): Ops[A] { type Out = Int } = new Ops[A] { type Out = Int }
         |}
         |
         |object RefinedCaller {
         |  val res: Int = Ops.toOps(42).run()
         |}
         |""".stripMargin
    for {
      _ <- initialize(
        s"""|/metals.json
            |{
            |  "a": { "scalaVersion": "2.13.18" }
            |}
            |/a/src/main/scala/demo/RefinedCaller.scala
            |$code
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus("a/src/main/scala/demo/RefinedCaller.scala")
      path = server.toPath("a/src/main/scala/demo/RefinedCaller.scala")
      bytes = Files.readAllBytes(path.toNIO)
      targetId = server.server.buildTargets
        .inverseSources(path)
        .get
        .getUri
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = List(
              ScalaCallsiteSelectionDocumentRequest(
                uri = path.toURI.toString,
                md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes),
                sourceSha256 =
                  ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes),
                positions = List(
                  posOfToken(code, "Ops.toOps(42).run()", "run")
                ).asJava,
              )
            ).asJava,
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      val doc = result.documents.get(0)
      assertEquals(doc.status, "AVAILABLE", clues(doc.reason))
      val row = doc.results.get(0)
      assertEquals(row.status, "AVAILABLE", clues(row.reason))
      val sel = row.selectedCallable
      assertEquals(sel.memberName, "run")
      assertEquals(sel.ownerSymbol, "demo/Ops#")
      assert(sel.receiver != null)
      assertEquals(sel.receiver.ownerSymbol, "demo/Ops#")
      assertEquals(sel.receiver.binaryOwner, "demo/Ops")
      assertEquals(sel.receiver.relationshipKind, "EXACT_OWNER")
    }
  }

  test("scala2-ct-sym-release-8-jdk-origin") {
    cleanWorkspace()
    val code =
      """|package demo
         |
         |import java.math.BigInteger
         |
         |object CtSymCaller {
         |  def check(a: BigInteger, b: BigInteger): Int =
         |    a.signum() + a.compareTo(b)
         |}
         |""".stripMargin
    for {
      _ <- initialize(
        s"""|/metals.json
            |{
            |  "a": {
            |    "scalaVersion": "2.13.18",
            |    "scalacOptions": ["-release", "8"]
            |  }
            |}
            |/a/src/main/scala/demo/CtSymCaller.scala
            |$code
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus("a/src/main/scala/demo/CtSymCaller.scala")
      path = server.toPath("a/src/main/scala/demo/CtSymCaller.scala")
      bytes = Files.readAllBytes(path.toNIO)
      targetId = server.server.buildTargets
        .inverseSources(path)
        .get
        .getUri
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = List(
              ScalaCallsiteSelectionDocumentRequest(
                uri = path.toURI.toString,
                md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes),
                sourceSha256 =
                  ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes),
                positions = List(
                  posOfToken(code, "a.signum()", "signum"),
                  posOfToken(code, "a.compareTo(b)", "compareTo"),
                ).asJava,
              )
            ).asJava,
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      val doc = result.documents.get(0)
      assertEquals(doc.status, "AVAILABLE", clues(doc.reason))
      val signum = doc.results.get(0).selectedCallable
      assertEquals(signum.memberName, "signum")
      assertEquals(signum.origin.kind, "BOOTCLASSPATH_OR_JDK")
      assertEquals(signum.origin.jdkModule, "java.base")
      assertEquals(signum.origin.entryPath, "java/math/BigInteger.class")
      val cmp = doc.results.get(1).selectedCallable
      assertEquals(cmp.memberName, "compareTo")
      assertEquals(cmp.origin.kind, "BOOTCLASSPATH_OR_JDK")
      assertEquals(cmp.origin.jdkModule, "java.base")
      assertEquals(cmp.origin.entryPath, "java/math/BigInteger.class")
    }
  }

  test("scala2-bounded-type-param-receiver-unwraps-upper-bound") {
    cleanWorkspace()
    val code =
      """|package demo
         |
         |trait Base {
         |  def baseMethod(): Int = 1
         |}
         |trait Sub extends Base
         |
         |object BoundedCaller {
         |  def enumLookup[E <: Enumeration](e: E, s: String): e.Value = e.withName(s)
         |  def subCall[S <: Sub](s: S): Int = s.baseMethod()
         |  def fBounded[C <: Comparable[C]](a: C, b: C): Int = a.compareTo(b)
         |}
         |""".stripMargin
    for {
      _ <- initialize(
        s"""|/metals.json
            |{
            |  "a": { "scalaVersion": "2.13.18" }
            |}
            |/a/src/main/scala/demo/BoundedCaller.scala
            |$code
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus("a/src/main/scala/demo/BoundedCaller.scala")
      path = server.toPath("a/src/main/scala/demo/BoundedCaller.scala")
      bytes = Files.readAllBytes(path.toNIO)
      targetId = server.server.buildTargets
        .inverseSources(path)
        .get
        .getUri
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = List(
              ScalaCallsiteSelectionDocumentRequest(
                uri = path.toURI.toString,
                md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes),
                sourceSha256 =
                  ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes),
                positions = List(
                  posOfToken(code, "e.withName(s)", "withName"),
                  posOfToken(code, "s.baseMethod()", "baseMethod"),
                  posOfToken(code, "a.compareTo(b)", "compareTo"),
                ).asJava,
              )
            ).asJava,
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      val doc = result.documents.get(0)
      assertEquals(doc.status, "AVAILABLE", clues(doc.reason))

      val enumRow = doc.results.get(0).selectedCallable
      assertEquals(enumRow.memberName, "withName")
      assertEquals(enumRow.ownerSymbol, "scala/Enumeration#")
      assertEquals(enumRow.receiver.ownerSymbol, "scala/Enumeration#")
      assertEquals(enumRow.receiver.binaryOwner, "scala/Enumeration")
      assertEquals(enumRow.receiver.relationshipKind, "EXACT_OWNER")

      val subRow = doc.results.get(1).selectedCallable
      assertEquals(subRow.memberName, "baseMethod")
      assertEquals(subRow.ownerSymbol, "demo/Base#")
      assertEquals(subRow.receiver.ownerSymbol, "demo/Sub#")
      assertEquals(subRow.receiver.binaryOwner, "demo/Sub")
      assertEquals(subRow.receiver.relationshipKind, "SUBTYPE")
      assertEquals(
        subRow.receiver.supertypeChain.asScala.toList,
        List("demo/Sub#", "demo/Base#"),
      )

      val fbRow = doc.results.get(2).selectedCallable
      assertEquals(fbRow.memberName, "compareTo")
      assertEquals(fbRow.ownerSymbol, "java/lang/Comparable#")
      assertEquals(fbRow.receiver.ownerSymbol, "java/lang/Comparable#")
      assertEquals(fbRow.receiver.relationshipKind, "EXACT_OWNER")
    }
  }

  test("scala2-wconf-error-downgraded-and-varargs-receiver-unwrapped") {
    cleanWorkspace()
    val warnAndVarargsCode =
      """|package demo
         |
         |import scala.util.Try
         |
         |object WconfAndVarargs {
         |  def sumAll(xs: Int*): Seq[Int] = xs.map(_ + 1)
         |}
         |""".stripMargin
    val realErrCode =
      """|package demo
         |
         |object WconfRealErr {
         |  val broken: Int = "not-an-int"
         |}
         |""".stripMargin
    for {
      _ <- initialize(
        s"""|/metals.json
            |{
            |  "a": {
            |    "scalaVersion": "2.13.18",
            |    "scalacOptions": ["-Wunused:imports", "-Wconf:any:error,cat=deprecation:silent"]
            |  }
            |}
            |/a/src/main/scala/demo/WconfAndVarargs.scala
            |$warnAndVarargsCode
            |/a/src/main/scala/demo/WconfRealErr.scala
            |$realErrCode
            |""".stripMargin
      )
      _ <- server.didOpenAndFocus("a/src/main/scala/demo/WconfAndVarargs.scala")
      warnPath = server.toPath("a/src/main/scala/demo/WconfAndVarargs.scala")
      errPath = server.toPath("a/src/main/scala/demo/WconfRealErr.scala")
      warnBytes = Files.readAllBytes(warnPath.toNIO)
      errBytes = Files.readAllBytes(errPath.toNIO)
      targetId = server.server.buildTargets
        .inverseSources(warnPath)
        .get
        .getUri
      result <- server.fullServer
        .scalaCallsiteSelectionEvidence(
          ScalaCallsiteSelectionParams(
            format = ScalaCallsiteSelectionEvidence.FormatVersion,
            buildTargetId = targetId,
            documents = List(
              ScalaCallsiteSelectionDocumentRequest(
                uri = warnPath.toURI.toString,
                md5 = ScalaCallsiteSelectionEvidence.md5Hex(warnBytes),
                sourceSha256 =
                  ScalaCallsiteSelectionEvidence.sha256Prefixed(warnBytes),
                positions = List(
                  posOfToken(warnAndVarargsCode, "xs.map(_ + 1)", "map")
                ).asJava,
              ),
              ScalaCallsiteSelectionDocumentRequest(
                uri = errPath.toURI.toString,
                md5 = ScalaCallsiteSelectionEvidence.md5Hex(errBytes),
                sourceSha256 =
                  ScalaCallsiteSelectionEvidence.sha256Prefixed(errBytes),
                positions = List(
                  posOfToken(realErrCode, "\"not-an-int\"", "\"not-an-int\"")
                ).asJava,
              ),
            ).asJava,
            limits = ScalaCallsiteSelectionLimits(2048, 64, 30000),
          )
        )
        .asScala
    } yield {
      assertEquals(result.status, "AVAILABLE", clues(result.reason))
      val warnDoc = result.documents.get(0)
      assertEquals(warnDoc.status, "AVAILABLE", clues(warnDoc.reason))
      val row = warnDoc.results.get(0)
      assertEquals(row.status, "AVAILABLE", clues(row.reason))
      val sel = row.selectedCallable
      assertEquals(sel.memberName, "map")
      assert(sel.receiver != null)
      assert(
        !sel.receiver.ownerSymbol.contains("<repeated>"),
        clues(sel.receiver.ownerSymbol),
      )
      assertEquals(sel.receiver.binaryOwner, "scala/collection/immutable/Seq")

      val errDoc = result.documents.get(1)
      assertEquals(errDoc.status, "DOCUMENT_DIAGNOSTICS", clues(errDoc.reason))
      assertEquals(errDoc.reason, "COMPILER_ERROR")
    }
  }
}
