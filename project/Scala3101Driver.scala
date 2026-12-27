import sbt._
import sbt.Keys._

import java.security.MessageDigest
import java.util.zip.ZipFile

// Build the single corrected class against the exact PC release. Its companion
// and the rest of the implementation continue to come from the original jar.
object Scala3101Driver {
  val version = "3.10.1"
  private val entry = "main/dotty/tools/pc/CachingDriver.scala"
  private val digest =
    "ca20a6878948f60e1629f16a54c41dbc440ec14079ccb8a1e7882c398978dfad"

  val source = Def.task {
    val artifact = s"scala3-presentation-compiler_3-$version-sources.jar"
    val archive = update.value.allFiles.find(_.getName == artifact).getOrElse {
      sys.error(s"Missing $artifact for the Scala $version driver fix")
    }
    val zip = new ZipFile(archive)
    val bytes =
      try {
        val file = Option(zip.getEntry(entry))
          .getOrElse(sys.error(s"Missing $entry in $artifact"))
        val in = zip.getInputStream(file)
        try in.readAllBytes()
        finally in.close()
      } finally zip.close()
    val sha = MessageDigest
      .getInstance("SHA-256")
      .digest(bytes)
      .map(b => f"$b%02x")
      .mkString
    require(sha == digest, s"Unexpected $entry in $artifact ($sha)")
    val original = new String(bytes, java.nio.charset.StandardCharsets.UTF_8)
    // didClose removes the unit but leaves lastCompiledURI set. None.forall
    // would skip compilation even if the reopened buffer had different text.
    val before = "compilationUnits.get(uri).forall("
    val after = "compilationUnits.get(uri).exists("
    require(original.contains(before), s"Missing cache predicate in $entry")
    val dest = (Compile / sourceManaged).value / "CachingDriver.scala"
    val fixed = original.replace(before, after)
    if (!dest.exists || IO.read(dest) != fixed) IO.write(dest, fixed)
    Seq(dest)
  }
}
