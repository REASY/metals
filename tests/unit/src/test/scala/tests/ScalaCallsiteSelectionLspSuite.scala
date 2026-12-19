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
      assertEquals(d0.results.get(1).selectedCallable.erasedJvmDescriptor, "(II)I")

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
      assertEquals(d2.results.get(0).selectedCallable.erasedJvmDescriptor, "(II)I")
      assertEquals(d2.results.get(1).selectedCallable.isConstructor, true)
      assertEquals(
        d2.results.get(1).selectedCallable.binaryOwner,
        "pilot/SecondBox",
      )
    }
  }
}
