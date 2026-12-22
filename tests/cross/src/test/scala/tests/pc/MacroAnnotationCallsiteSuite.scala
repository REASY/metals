package tests.pc

import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeUnit

import scala.meta.internal.jdk.CollectionConverters._
import scala.meta.internal.metals.CompilerVirtualFileParams

import com.google.gson.JsonObject
import com.google.gson.JsonParser
import coursierapi.Dependency
import org.eclipse.lsp4j.Position
import tests.BasePCSuite

abstract class BaseMacroAnnotationCallsiteSuite extends BasePCSuite {
  override def munitIgnore: Boolean = scalaVersion != "2.13.18"

  override protected def extraDependencies(
      scalaVersion: String
  ): Seq[Dependency] =
    Seq(Dependency.of("io.circe", "circe-generic_2.13", "0.14.16"))

  protected val source: String =
    """package example
      |object Example {
      |  @io.circe.generic.JsonCodec final case class Item(i: Int)
      |  object Item { def spliced(): Unit = println(42) }
      |  val decoder = implicitly[io.circe.Decoder[Item]]
      |  def ordinary(): Unit = println()
      |  val value = shapeless.Witness(42)
      |}
      |""".stripMargin

  private val file = tmp.toNIO.resolve("Example.scala")

  protected def inspect(code: String): JsonObject = {
    val params = CompilerVirtualFileParams(file.toUri, code)
    val lines = code.split("\n")
    val positions =
      List(3, 5).map(i =>
        new Position(
          i,
          lines(i).indexOf(
            if (lines(i).contains("Some(1)")) "Some" else "println"
          )
        )
      ) :+
        new Position(6, lines(6).indexOf("Witness"))
    val json = presentationCompiler
      .scalaCallsiteSelectionEvidenceJson(params, positions.asJava)
      .get(30, TimeUnit.SECONDS)
    JsonParser.parseString(json).getAsJsonObject
  }

  protected def checkRejected(code: String): Unit = {
    val root = inspect(code)
    assertEquals(root.get("reason").getAsString, "COMPILER_ERROR")
    assertEquals(root.getAsJsonArray("results").size(), 0)
  }

  protected def checkSelections(code: String, spliced: String): Unit = {
    val root = inspect(code)
    assertEquals(root.get("status").getAsString, "AVAILABLE")
    val rows = root.getAsJsonArray("results")
    assertEquals(rows.size(), 3)
    val macroCall = rows.get(2).getAsJsonObject
    assertEquals(macroCall.get("status").getAsString, "MACRO_EXPANDED")
    assert(macroCall.get("selectedCallable").isJsonNull)
    List((3, spliced), (5, "scala/Predef.println().")).zipWithIndex.foreach {
      case ((line, expected), i) =>
        val row = rows.get(i).getAsJsonObject
        assertEquals(row.get("status").getAsString, "AVAILABLE")
        assertEquals(
          row
            .getAsJsonObject("selectedCallable")
            .get("semanticdbSymbol")
            .getAsString,
          expected
        )
        val range = row.getAsJsonObject("tokenRange")
        val start = range.getAsJsonObject("start")
        val end = range.getAsJsonObject("end")
        assertEquals(start.get("line").getAsInt, line)
        assertEquals(end.get("line").getAsInt, line)
        val offset = code.split("\n")(line).indexOf("println")
        assertEquals(start.get("character").getAsInt, offset)
        assertEquals(end.get("character").getAsInt, offset + "println".length)
    }
    assert(!Files.exists(file))
  }
}

class MacroAnnotationCallsiteSuite extends BaseMacroAnnotationCallsiteSuite {
  override protected def scalacOptions(classpath: Seq[Path]): Seq[String] =
    Seq("-Ymacro-annotations", "-Yrangepos")

  test("annotation-generated-implicit-does-not-hide-ordinary-call") {
    checkSelections(source, "scala/Predef.println(+1).")
  }

  test("same-uri-edits-do-not-reuse-generated-evidence") {
    checkRejected(source.replace("@io.circe.generic.JsonCodec ", ""))
    checkRejected(source.replace("println(42)", "println(unknownValue)"))
    checkSelections(
      source.replace("println(42)", "println()"),
      "scala/Predef.println()."
    )
  }
}

class DisabledMacroAnnotationCallsiteSuite
    extends BaseMacroAnnotationCallsiteSuite {
  test("missing-flag-never-enables-macro-annotations") {
    checkRejected(source)
  }
}

class ShadowedMacroAnnotationCallsiteSuite
    extends BaseMacroAnnotationCallsiteSuite {
  private val sibling = tmp.resolve("Some.scala").toNIO

  override protected def sourceFiles: Seq[Path] = Seq(sibling)

  override protected def scalacOptions(classpath: Seq[Path]): Seq[String] =
    Seq("-Ymacro-annotations", "-Yrangepos")

  test("sibling-declaration-prevents-batch-only-stdlib-selection") {
    Files.write(
      sibling,
      "package example\nobject Some { def apply(i: Int): Int = i }".getBytes(
        "UTF-8"
      )
    )
    val text = source.replace(
      "def ordinary(): Unit = println()",
      "def ordinary() = Some(1)"
    )
    val clean = text
      .replace("@io.circe.generic.JsonCodec ", "")
      .replace(
        "val decoder = implicitly[io.circe.Decoder[Item]]",
        ""
      )
    val direct = inspect(clean).getAsJsonArray("results").get(1).getAsJsonObject
    assertEquals(
      direct
        .getAsJsonObject("selectedCallable")
        .get("semanticdbSymbol")
        .getAsString,
      "example/Some.apply()."
    )
    val row = inspect(text).getAsJsonArray("results").get(1).getAsJsonObject
    assertEquals(
      row.get("reason").getAsString,
      "MACRO_ANNOTATION_SELECTION_MISMATCH"
    )
    assertEquals(row.get("status").getAsString, "UNAVAILABLE")
    assert(row.get("selectedCallable").isJsonNull)
    checkSelections(source, "scala/Predef.println(+1).")
  }
}

class SemanticdbMacroAnnotationCallsiteSuite
    extends BaseMacroAnnotationCallsiteSuite {
  override protected def scalacOptions(classpath: Seq[Path]): Seq[String] =
    Seq("-Ymacro-annotations", "-Yrangepos", "-Xplugin-require:semanticdb")

  test("filtered-semanticdb-plugin-does-not-block-typer") {
    checkSelections(source, "scala/Predef.println(+1).")
  }
}

class MissingPluginMacroAnnotationCallsiteSuite
    extends BaseMacroAnnotationCallsiteSuite {
  override protected def scalacOptions(classpath: Seq[Path]): Seq[String] =
    Seq(
      "-Ymacro-annotations",
      "-Yrangepos",
      "-Xplugin-require:semanticdb",
      "-Xplugin-require:missing"
    )

  test("other-required-plugins-are-still-required") {
    checkRejected(source)
  }
}
