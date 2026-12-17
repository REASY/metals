package tests.parsing

import java.nio.file.Files

import scala.jdk.CollectionConverters.*

import scala.meta.internal.metals.BuildInfo as V
import scala.meta.internal.mtags.Mtags
import scala.meta.internal.parsing.DocumentSymbolProvider
import scala.meta.io.AbsolutePath

import tests.BaseSuite
import tests.TreeUtils

class UnbufferedDocumentSymbolSuite extends BaseSuite {
  test("capture-checking-source-before-did-open") {
    val (buffers, trees) = TreeUtils.getTrees(V.scala3)
    val symbols = new DocumentSymbolProvider(
      trees = trees,
      mtags = () => Mtags.testingSingleton,
      buffers = buffers,
      supportsHierarchicalDocumentSymbols = false,
    )
    val path = AbsolutePath(Files.createTempFile("Factory", ".scala"))
    val body =
      """|trait Factory {
         |  def keep(xs: List[Int]^): List[Int]^{xs}
         |}
         |""".stripMargin
    val source = "import language.experimental.captureChecking\n" + body

    try {
      Files.writeString(path.toNIO, source)
      val methods = symbols.documentSymbols(path).toOption.get.asScala
      val keep = methods.find(_.getName == "keep")
      assertEquals(keep.map(_.getLocation.getRange.getStart.getLine), Some(2))
      assert(buffers.get(path).isEmpty)

      // The same text without the experimental import cannot opt in.
      Files.writeString(path.toNIO, body)
      assert(symbols.documentSymbols(path).toOption.get.isEmpty)
      assert(trees.tokenized(path).isEmpty)

      // An open buffer still takes precedence over the file on disk.
      buffers.put(path, source)
      assert(
        symbols
          .documentSymbols(path)
          .toOption
          .get
          .asScala
          .exists(_.getName == "keep")
      )
    } finally {
      Files.deleteIfExists(path.toNIO)
    }
  }
}
