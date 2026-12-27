package scala.meta.internal.metals

import java.net.URL
import java.net.URLClassLoader

import scala.util.Using

/**
 * The 3.10.1 driver considers a closed document a cache hit. Load the
 * source-corrected class built by project/Scala3101Driver.scala in the
 * compiler's own loader. All other classes, including its companion, retain
 * their release implementations. A missing repair is a packaging error.
 */
private[metals] final class Scala3101CompilerClassLoader(
    urls: Array[URL],
    parent: ClassLoader,
) extends URLClassLoader(urls, parent) {
  override protected def findClass(name: String): Class[?] =
    if (name != "dotty.tools.pc.CachingDriver") super.findClass(name)
    else {
      val path = "/META-INF/metals/pc/3.10.1/CachingDriver.class"
      val resource = Option(getClass.getResourceAsStream(path)).getOrElse {
        throw new ClassNotFoundException(s"Missing Metals resource $path")
      }
      val bytes = Using.resource(resource)(_.readAllBytes())
      defineClass(name, bytes, 0, bytes.length)
    }
}
