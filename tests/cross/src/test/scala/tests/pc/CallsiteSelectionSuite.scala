package tests.pc

import java.net.URI
import java.util.concurrent.TimeUnit

import scala.meta.internal.jdk.CollectionConverters._
import scala.meta.internal.metals.CompilerVirtualFileParams

import com.google.gson.JsonObject
import com.google.gson.JsonParser
import coursierapi.Dependency
import org.eclipse.lsp4j.{Position => LspPosition}
import tests.BasePCSuite

class CallsiteSelectionSuite extends BasePCSuite {
  override def munitIgnore: Boolean = !scalaVersion.startsWith("2.")

  override protected def extraDependencies(
      scalaVersion: String
  ): Seq[Dependency] =
    if (scalaVersion.startsWith("2."))
      Seq(Dependency.of("org.scala-lang", "scala-reflect", scalaVersion))
    else Nil

  private def posOf(source: String, marker: String): LspPosition = {
    val lines = source.split("\n", -1)
    val lineIdx = lines.indexWhere(_.contains(marker))
    assert(lineIdx >= 0, s"Marker not found: $marker")
    val col = lines(lineIdx).indexOf(marker)
    new LspPosition(lineIdx, col)
  }

  private def posOfToken(
      source: String,
      lineMarker: String,
      token: String
  ): LspPosition = {
    val lines = source.split("\n", -1)
    val lineIdx = lines.indexWhere(_.contains(lineMarker))
    assert(lineIdx >= 0, s"Line marker not found: $lineMarker")
    val base = lines(lineIdx).indexOf(lineMarker)
    val rel = lines(lineIdx).indexOf(token, base)
    assert(rel >= 0, s"Token '$token' not found in line: ${lines(lineIdx)}")
    new LspPosition(lineIdx, rel)
  }

  private def inspect(
      source: String,
      positions: List[LspPosition]
  ): JsonObject = {
    val json = presentationCompiler
      .scalaCallsiteSelectionEvidenceJson(
        CompilerVirtualFileParams(new URI("file:///Use.scala"), source),
        positions.asJava
      )
      .get(30, TimeUnit.SECONDS)
    assert(json != null && json.nonEmpty, "Expected non-empty JSON payload")
    JsonParser.parseString(json).getAsJsonObject
  }

  test("overloads-synthetic-apply-constructor-subtype-and-census") {
    val source =
      """package pilot
        |object Lib {
        |  def test(x: Int): Int = x + 1
        |  def test(s: String): Int = s.length
        |}
        |object Exists {
        |  def apply(path: String): Boolean = path.nonEmpty
        |}
        |object os {
        |  object exists {
        |    def apply(path: String): Boolean = path.nonEmpty
        |  }
        |}
        |class UnitTester(val label: String) {
        |  def this(n: Int) = this(n.toString)
        |}
        |trait AssertionsBase {
        |  def assertEquals(a: Int, b: Int): Unit = ()
        |}
        |abstract class FunSuiteMid extends AssertionsBase
        |final class MySuite extends FunSuiteMid {
        |  def runSuite(): Unit = {
        |    assertEquals(1, 1)
        |  }
        |}
        |object Use {
        |  val sb = new java.lang.StringBuilder()
        |  val a = sb.append(1)
        |  val b = sb.append("hi")
        |  val c = Exists("hi")
        |  val c2 = os.exists("hi")
        |  val d = new UnitTester("abc")
        |  val e = Lib.test(1)
        |  val f = Lib.test("x")
        |  val g = java.lang.Math.max(1, 2)
        |  val suite = new MySuite()
        |  val h = suite.assertEquals(2, 2)
        |}
        |""".stripMargin

    val positions = List(
      posOfToken(source, "sb.append(1)", "append"),
      posOfToken(source, "sb.append(\"hi\")", "append"),
      posOfToken(source, "Exists(\"hi\")", "Exists"),
      posOfToken(source, "os.exists(\"hi\")", "exists"),
      posOfToken(source, "new UnitTester(\"abc\")", "UnitTester"),
      posOfToken(source, "Lib.test(1)", "test"),
      posOfToken(source, "Lib.test(\"x\")", "test"),
      posOfToken(source, "Math.max(1, 2)", "max"),
      posOfToken(source, "suite.assertEquals(2, 2)", "assertEquals"),
      posOfToken(source, "assertEquals(1, 1)", "assertEquals"),
      posOf(source, "package pilot") // non-callsite position
    )

    val root = inspect(source, positions)
    assertEquals(root.get("status").getAsString, "AVAILABLE")
    val results = root.getAsJsonArray("results")
    assertEquals(results.size(), positions.size)

    def callableAt(i: Int): JsonObject = {
      val item = results.get(i).getAsJsonObject
      assertEquals(
        item.get("status").getAsString,
        "AVAILABLE",
        clues(item.toString)
      )
      item.getAsJsonObject("selectedCallable")
    }

    // 0: sb.append(1)
    val sbInt = callableAt(0)
    assertEquals(
      sbInt.get("ownerSymbol").getAsString,
      "java/lang/StringBuilder#"
    )
    assertEquals(
      sbInt.get("binaryOwner").getAsString,
      "java/lang/StringBuilder"
    )
    assertEquals(sbInt.get("memberName").getAsString, "append")
    assertEquals(
      sbInt.get("erasedJvmDescriptor").getAsString,
      "(I)Ljava/lang/StringBuilder;"
    )
    assertEquals(sbInt.get("isJavaDefined").getAsBoolean, true)
    assertEquals(sbInt.get("isConstructor").getAsBoolean, false)
    val sbOrigin = sbInt.getAsJsonObject("origin")
    assertEquals(sbOrigin.get("kind").getAsString, "BOOTCLASSPATH_OR_JDK")
    assertEquals(sbOrigin.get("jdkModule").getAsString, "java.base")
    val sbRecv = sbInt.getAsJsonObject("receiver")
    assertEquals(sbRecv.get("relationshipKind").getAsString, "EXACT_OWNER")

    // 1: sb.append("hi")
    val sbStr = callableAt(1)
    assertEquals(
      sbStr.get("erasedJvmDescriptor").getAsString,
      "(Ljava/lang/String;)Ljava/lang/StringBuilder;"
    )
    assertNotEquals(
      sbInt.get("semanticdbSymbol").getAsString,
      sbStr.get("semanticdbSymbol").getAsString
    )

    // 2: Exists("hi") synthetic apply
    val existsCall = callableAt(2)
    assertEquals(existsCall.get("ownerSymbol").getAsString, "pilot/Exists.")
    assertEquals(existsCall.get("binaryOwner").getAsString, "pilot/Exists$")
    assertEquals(existsCall.get("memberName").getAsString, "apply")
    assertEquals(
      existsCall.get("erasedJvmDescriptor").getAsString,
      "(Ljava/lang/String;)Z"
    )
    assertEquals(existsCall.get("isSyntheticApply").getAsBoolean, true)
    assertEquals(existsCall.get("isOwnerObject").getAsBoolean, true)

    // 3: os.exists("hi") qualified synthetic apply
    val osExists = callableAt(3)
    assertEquals(osExists.get("ownerSymbol").getAsString, "pilot/os.exists.")
    assertEquals(osExists.get("binaryOwner").getAsString, "pilot/os$exists$")
    assertEquals(osExists.get("memberName").getAsString, "apply")
    assertEquals(osExists.get("isSyntheticApply").getAsBoolean, true)

    // 4: new UnitTester("abc")
    val ctor = callableAt(4)
    assertEquals(ctor.get("ownerSymbol").getAsString, "pilot/UnitTester#")
    assertEquals(ctor.get("binaryOwner").getAsString, "pilot/UnitTester")
    assertEquals(ctor.get("memberName").getAsString, "<init>")
    assertEquals(
      ctor.get("erasedJvmDescriptor").getAsString,
      "(Ljava/lang/String;)V"
    )
    assertEquals(ctor.get("isConstructor").getAsBoolean, true)
    assertEquals(ctor.get("isSyntheticApply").getAsBoolean, false)

    // 5 & 6: Lib.test(1) vs Lib.test("x")
    val testInt = callableAt(5)
    val testStr = callableAt(6)
    assertEquals(testInt.get("binaryOwner").getAsString, "pilot/Lib$")
    assertEquals(testInt.get("erasedJvmDescriptor").getAsString, "(I)I")
    assertEquals(
      testStr.get("erasedJvmDescriptor").getAsString,
      "(Ljava/lang/String;)I"
    )
    assertNotEquals(
      testInt.get("semanticdbSymbol").getAsString,
      testStr.get("semanticdbSymbol").getAsString
    )

    // 7: java.lang.Math.max(1, 2)
    val mathMax = callableAt(7)
    assertEquals(mathMax.get("binaryOwner").getAsString, "java/lang/Math")
    assertEquals(mathMax.get("memberName").getAsString, "max")
    assertEquals(mathMax.get("erasedJvmDescriptor").getAsString, "(II)I")
    assertEquals(mathMax.get("isStatic").getAsBoolean, true)
    assertEquals(mathMax.get("isOwnerObject").getAsBoolean, false)
    assertEquals(mathMax.get("isJavaDefined").getAsBoolean, true)

    // 8 & 9: subtype supertypeChain (MySuite -> FunSuiteMid -> AssertionsBase)
    for (idx <- List(8, 9)) {
      val ae = callableAt(idx)
      assertEquals(ae.get("ownerSymbol").getAsString, "pilot/AssertionsBase#")
      assertEquals(ae.get("isOwnerInterface").getAsBoolean, true)
      assertEquals(ae.get("isDefaultMethod").getAsBoolean, true)
      val recv = ae.getAsJsonObject("receiver")
      assertEquals(recv.get("ownerSymbol").getAsString, "pilot/MySuite#")
      assertEquals(recv.get("relationshipKind").getAsString, "SUBTYPE")
      val chain = recv
        .getAsJsonArray("supertypeChain")
        .asScala
        .map(_.getAsString)
        .toList
      assertEquals(
        chain,
        List(
          "pilot/MySuite#",
          "pilot/FunSuiteMid#",
          "pilot/AssertionsBase#"
        )
      )
    }

    // 10: non-callsite position
    val nonCall = results.get(10).getAsJsonObject
    assertEquals(nonCall.get("status").getAsString, "UNAVAILABLE")
    assertEquals(nonCall.get("reason").getAsString, "NO_CALLSITE_AT_POSITION")
  }

  test("macro-call-is-classified-as-macro-expanded") {
    // Use scala.reflect.runtime.universe.reify which is a precompiled Scala 2 macro
    val callerSource =
      """package pilot
        |object UseMacro {
        |  val expr = scala.reflect.runtime.universe.reify(1 + 2)
        |}
        |""".stripMargin
    val pos = posOfToken(callerSource, "reify(1 + 2)", "reify")
    val root = inspect(callerSource, List(pos))
    assertEquals(
      root.get("status").getAsString,
      "AVAILABLE",
      clues(root.toString)
    )
    val item = root.getAsJsonArray("results").get(0).getAsJsonObject
    assertEquals(
      item.get("status").getAsString,
      "MACRO_EXPANDED",
      clues(item.toString)
    )
    assert(item.get("selectedCallable").isJsonNull)
  }

  test("document-diagnostics-fails-closed") {
    val source =
      """package pilot
        |object Broken {
        |  val x = unknownSymbol(1)
        |}
        |""".stripMargin
    val root = inspect(source, List(new LspPosition(2, 10)))
    assertEquals(root.get("status").getAsString, "DOCUMENT_DIAGNOSTICS")
    assertEquals(root.get("reason").getAsString, "COMPILER_ERROR")
  }

  test("java-interface-static-and-array-of-value-class-erasure") {
    val source =
      """package pilot
        |final class Meter(val v: Int) extends AnyVal
        |object ValueOps {
        |  def takeOne(m: Meter): Int = m.v
        |  def takeArr(ms: Array[Meter]): Int = ms.length
        |  def takeInts(xs: Array[Int]): Int = xs.length
        |}
        |object UseFixes {
        |  val cmp = java.util.Comparator.naturalOrder[String]()
        |  val entry = java.util.Map.entry("k", "v")
        |  val a = ValueOps.takeOne(new Meter(1))
        |  val b = ValueOps.takeArr(Array(new Meter(1)))
        |  val c = ValueOps.takeInts(Array(1))
        |}
        |""".stripMargin

    val positions = List(
      posOfToken(source, "Comparator.naturalOrder", "naturalOrder"),
      posOfToken(source, "Map.entry(\"k\", \"v\")", "entry"),
      posOfToken(source, "ValueOps.takeOne", "takeOne"),
      posOfToken(source, "ValueOps.takeArr", "takeArr"),
      posOfToken(source, "ValueOps.takeInts", "takeInts")
    )

    val root = inspect(source, positions)
    assertEquals(
      root.get("status").getAsString,
      "AVAILABLE",
      clues(root.toString)
    )
    val results = root.getAsJsonArray("results")
    assertEquals(results.size(), positions.size)

    // P1-2: Java interface static methods
    val cmp = results.get(0).getAsJsonObject.getAsJsonObject("selectedCallable")
    assertEquals(cmp.get("ownerSymbol").getAsString, "java/util/Comparator#")
    assertEquals(cmp.get("binaryOwner").getAsString, "java/util/Comparator")
    assertEquals(cmp.get("isStatic").getAsBoolean, true)
    assertEquals(cmp.get("isOwnerInterface").getAsBoolean, true)
    assertEquals(cmp.get("isOwnerFinal").getAsBoolean, false)
    assertEquals(cmp.get("isOwnerObject").getAsBoolean, false)
    assertEquals(cmp.get("isJavaDefined").getAsBoolean, true)

    val mapEntry =
      results.get(1).getAsJsonObject.getAsJsonObject("selectedCallable")
    assertEquals(mapEntry.get("ownerSymbol").getAsString, "java/util/Map#")
    assertEquals(mapEntry.get("binaryOwner").getAsString, "java/util/Map")
    assertEquals(mapEntry.get("isStatic").getAsBoolean, true)
    assertEquals(mapEntry.get("isOwnerInterface").getAsBoolean, true)
    assertEquals(mapEntry.get("isOwnerFinal").getAsBoolean, false)
    assertEquals(mapEntry.get("isOwnerObject").getAsBoolean, false)

    // P1-3: Value class scalar vs Array[ValueClass] vs Array[Int]
    val takeOne =
      results.get(2).getAsJsonObject.getAsJsonObject("selectedCallable")
    assertEquals(takeOne.get("erasedJvmDescriptor").getAsString, "(I)I")

    val takeArr =
      results.get(3).getAsJsonObject.getAsJsonObject("selectedCallable")
    assertEquals(
      takeArr.get("erasedJvmDescriptor").getAsString,
      "([Lpilot/Meter;)I"
    )

    val takeInts =
      results.get(4).getAsJsonObject.getAsJsonObject("selectedCallable")
    assertEquals(takeInts.get("erasedJvmDescriptor").getAsString, "([I)I")
  }
}
