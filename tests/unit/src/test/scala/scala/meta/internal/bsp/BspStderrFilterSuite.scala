package scala.meta.internal.bsp

import tests.BaseSuite

class BspStderrFilterSuite extends BaseSuite {
  private val notice = "bsp] BSP disabled for target file:///workspace/example"

  test("mill-deduplicates-only-identical-target-notices") {
    val filter = new BspStderrFilter("mill-bsp")
    assert(filter.shouldLog(notice))
    assert(filter.shouldLog(notice + "/nested"))
    assert(!filter.shouldLog(notice))
    assert(new BspStderrFilter("mill-bsp").shouldLog(notice))
    val other = new BspStderrFilter("sbt")
    for (_ <- 1 to 2) {
      assert(other.shouldLog(notice))
      assert(filter.shouldLog("[error] compile failed"))
      assert(filter.shouldLog(notice + " failed to compile"))
      assert(filter.shouldLog(notice + "x" * 1024))
    }
  }

  test("mill-does-not-drop-unseen-notices-at-the-bound") {
    val filter = new BspStderrFilter("mill-bsp")
    for (id <- 0 until 8192) assert(filter.shouldLog(notice + id))
    assert(!filter.shouldLog(notice + 0))
    assert(filter.shouldLog(notice + 8192))
    assert(filter.shouldLog(notice + 8192))
  }
}
