package scala.meta.internal.metals.mbt

import scala.meta.internal.semanticdb as s
import scala.meta.io.AbsolutePath

class CompilerDocumentsSuite extends munit.FunSuite {
  private val slot = (AbsolutePath("Source.scala"), true)
  private val document = s.TextDocument(uri = "Source.scala")

  test("identity-epoch-and-mode-must-agree") {
    val cache = new CompilerDocuments[String](() => 8)
    val first = new String("compiler")
    val other = new String("compiler")
    val ref = cache.put(slot, first, "a", document)
    assertEquals(cache.get(slot, first, "a"), Some(document))
    assertEquals(cache.get(slot, other, "a"), None)
    assertEquals(cache.get(slot, first, "b"), None)
    assertEquals(cache.get((slot._1, false), first, "a"), None)
    ref.clear()
    assertEquals(cache.get(slot, first, "a"), None)
  }

  test("retirement-and-cancellation-cannot-remove-a-replacement") {
    val cache = new CompilerDocuments[Object](() => 2)
    val compiler = new Object
    val old = cache.put(slot, compiler, "a", document)
    val current = cache.put(slot, compiler, "b", document)
    old.enqueue()
    cache.remove(slot, old)
    assertEquals(cache.get(slot, compiler, "b"), Some(document))
    assertEquals(cache.get(slot, compiler, "a"), None)
    cache.remove(slot, current)
    assertEquals(cache.get(slot, compiler, "b"), None)
  }

  test("queue-drain-precedes-lru-eviction") {
    val cache = new CompilerDocuments[Object](() => 2)
    val compiler = new Object
    cache.put(slot, compiler, "a", document)
    val retired = cache.put((slot._1, false), compiler, "a", document)
    retired.enqueue()
    cache.put((AbsolutePath("Other.scala"), true), compiler, "a", document)
    assertEquals(cache.get(slot, compiler, "a"), Some(document))
    cache.put((slot._1, false), compiler, "a", document)
    assertEquals(
      cache.get((AbsolutePath("Other.scala"), true), compiler, "a"),
      None,
    )
  }
}
