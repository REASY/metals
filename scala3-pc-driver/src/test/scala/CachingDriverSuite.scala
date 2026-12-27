import java.net.URI
import java.nio.file.Paths

import scala.meta.pc.SemanticdbFileManager
import scala.meta.pc.SourcePathMode

import dotty.tools.dotc.util.SourceFile
import dotty.tools.pc.CachingDriver

class CachingDriverSuite extends munit.FunSuite {
  private val uri = URI.create("file:///Reopen.scala")
  private val original = "object Reopen { val a = Set(1, 2) }"
  private val edited = "object Reopen { val b = List(3) }"

  private def driver(): CachingDriver = {
    val library =
      classOf[Option[?]].getProtectionDomain.getCodeSource.getLocation
    CachingDriver(
      List("-classpath", Paths.get(library.toURI).toString),
      () => java.util.Collections.emptyList(),
      SemanticdbFileManager.EMPTY,
      SourcePathMode.DISABLED,
    )
  }

  private def compile(pc: CachingDriver, text: String) = {
    pc.run(uri, SourceFile.virtual(uri, text))
    val unit =
      pc.compilationUnits.getOrElse(uri, fail("No unit for reopened URI"))
    assertEquals(unit.source.textContent(), text)
    unit
  }

  test("same-uri-and-content-reuses-only-a-live-unit") {
    val pc = driver()
    val first = compile(pc, original)
    assert(compile(pc, original) eq first)
    pc.close(uri)
    assert(!pc.compilationUnits.contains(uri))
    val reopened = compile(pc, original)
    assert(reopened ne first)
    assert(compile(pc, edited) ne reopened)
  }

  test("reopen-with-new-content-compiles-before-any-other-request") {
    val pc = driver()
    compile(pc, original)
    pc.close(uri)
    val reopened = compile(pc, edited)
    assert(compile(pc, edited) eq reopened)
  }
}
