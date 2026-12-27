package tests

import java.io.File
import java.net.URLClassLoader
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.util as ju
import java.util.jar.JarEntry
import java.util.jar.JarOutputStream

import scala.concurrent.Await
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters.*

import scala.meta.internal.metals.EmptyCancelToken
import scala.meta.internal.metals.Scala3TastySelectionProvider
import scala.meta.internal.metals.ScalaCallsiteSelectionDocumentRequest
import scala.meta.internal.metals.ScalaCallsiteSelectionEvidence
import scala.meta.io.AbsolutePath

import com.google.gson.Gson
import com.google.gson.JsonArray
import com.google.gson.JsonObject
import com.google.gson.JsonParser
import coursierapi.Dependency
import coursierapi.Fetch
import org.eclipse.lsp4j as l

class Scala3TastyCallsiteSelectionSuite extends BaseSuite {

  private def resolveScala3CompilerJars(scalaVersion: String): Seq[Path] =
    Fetch
      .create()
      .addDependencies(
        Dependency.of("org.scala-lang", "scala3-compiler_3", scalaVersion)
      )
      .fetch()
      .asScala
      .map(_.toPath.toAbsolutePath.normalize())
      .toSeq

  private def compileScala3(
      compilerJars: Seq[Path],
      classpath: Seq[Path],
      outDir: Path,
      sources: Seq[Path],
  ): Unit = {
    Files.createDirectories(outDir)
    val urls = compilerJars.map(_.toUri.toURL).toArray
    val cl = new URLClassLoader(urls, ClassLoader.getPlatformClassLoader())
    val prevCl = Thread.currentThread().getContextClassLoader
    Thread.currentThread().setContextClassLoader(cl)
    try {
      val mainCls = Class.forName("dotty.tools.dotc.Main", true, cl)
      val processMethod =
        mainCls.getMethod("process", classOf[Array[String]])
      val cpStr = (classpath :+ outDir)
        .map(_.toAbsolutePath.normalize().toString)
        .distinct
        .mkString(File.pathSeparator)
      val args = Array(
        "-d",
        outDir.toAbsolutePath.normalize().toString,
        "-classpath",
        cpStr,
      ) ++ sources.map(_.toAbsolutePath.normalize().toString)
      val reporter = processMethod.invoke(null, args)
      val hasErrors =
        reporter.getClass
          .getMethod("hasErrors")
          .invoke(reporter)
          .asInstanceOf[Boolean]
      assert(!hasErrors, s"Scala 3 compilation failed for $sources")
    } finally {
      Thread.currentThread().setContextClassLoader(prevCl)
      cl.close()
    }
  }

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

  private def packageDirAsJar(dir: Path, jarPath: Path): Unit = {
    Files.createDirectories(jarPath.getParent)
    val jos = new JarOutputStream(Files.newOutputStream(jarPath))
    try {
      val stream = Files.walk(dir)
      try {
        stream.iterator().asScala.filter(Files.isRegularFile(_)).foreach { f =>
          val rel = dir.relativize(f).toString.replace('\\', '/')
          jos.putNextEntry(new JarEntry(rel))
          jos.write(Files.readAllBytes(f))
          jos.closeEntry()
        }
      } finally {
        stream.close()
      }
    } finally {
      jos.close()
    }
  }

  private def runScala3VersionCheck(scalaVersion: String): Unit = {
    val tmpRoot = Files.createTempDirectory(s"metals-tasty-$scalaVersion-")
    val wsDir = tmpRoot.resolve("ws")
    val srcDir = wsDir.resolve("src/main/scala/pilot")
    val upstreamSrcDir = wsDir.resolve("upstream/src/main/scala/pilot")
    val upstreamOutDir = wsDir.resolve("upstream-classes")
    val depSrcDir = tmpRoot.resolve("dep-src/pilot")
    val depOutDir = tmpRoot.resolve("dep-classes")
    val depJar = tmpRoot.resolve("deps/jardep.jar")
    val outDir = tmpRoot.resolve("classes")
    Files.createDirectories(srcDir)
    Files.createDirectories(upstreamSrcDir)
    Files.createDirectories(depSrcDir)

    val compilerJars = resolveScala3CompilerJars(scalaVersion)
    val upstreamSource =
      """package pilot
        |object UpstreamLib {
        |  def ping(x: Int): Int = x + 100
        |  trait Workspace {
        |    def workspace: String
        |  }
        |  final class WorkspaceImpl extends Workspace {
        |    def workspace: String = "/ws"
        |  }
        |  def makeWorkspace(): Workspace = new WorkspaceImpl()
        |}
        |""".stripMargin
    val upstreamFile = upstreamSrcDir.resolve("UpstreamLib.scala")
    Files.writeString(upstreamFile, upstreamSource, StandardCharsets.UTF_8)
    compileScala3(compilerJars, compilerJars, upstreamOutDir, Seq(upstreamFile))

    val depSource =
      """package pilot
        |object JarDep {
        |  trait Nested {
        |    def label: String
        |  }
        |  final class NestedImpl extends Nested {
        |    def label: String = "jar-ok"
        |  }
        |  def makeNested(): Nested = new NestedImpl()
        |}
        |""".stripMargin
    val depFile = depSrcDir.resolve("JarDep.scala")
    Files.writeString(depFile, depSource, StandardCharsets.UTF_8)
    compileScala3(compilerJars, compilerJars, depOutDir, Seq(depFile))
    packageDirAsJar(depOutDir, depJar)

    val macrosSource =
      """package pilot
        |import scala.quoted.*
        |object Macros {
        |  inline def mac(x: Int): Int = ${ macImpl('x) }
        |  def macImpl(x: Expr[Int])(using Quotes): Expr[Int] = '{ $x + 1 }
        |}
        |""".stripMargin
    val macrosFile = srcDir.resolve("Macros.scala")
    Files.writeString(macrosFile, macrosSource, StandardCharsets.UTF_8)
    compileScala3(compilerJars, compilerJars, outDir, Seq(macrosFile))

    val useSource =
      """package pilot
        |object Outer {
        |  class Inner
        |}
        |class Meter(val v: Double) extends AnyVal
        |object OpaqueTypes {
        |  opaque type UserId = Long
        |  def make(raw: Long): UserId = raw
        |  def unwrap(id: UserId): Long = id
        |}
        |object Lib {
        |  def test(x: Int): Int = x + 1
        |  def test(s: String): Int = s.length
        |  inline def inc(x: Int): Int = x + 1
        |  def prop: Outer.Inner = new Outer.Inner()
        |  def acceptNested(m: java.nio.channels.FileChannel.MapMode, in: Outer.Inner): Outer.Inner = in
        |  def meterAdd(m: Meter)(byName: => Int): Meter = new Meter(m.v + byName)
        |  def takeUnit(u: Unit): Unit = ()
        |}
        |object Exists {
        |  def apply(path: String): Boolean = path.nonEmpty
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
        |  val d = new UnitTester("abc")
        |  val d2 = UnitTester(42)
        |  val e = Lib.test(1)
        |  val f = Lib.test("x")
        |  val g = Lib.inc(10)
        |  val h = Macros.mac(20)
        |  val suite = new MySuite()
        |  val i = suite.assertEquals(2, 2)
        |  val j = new scala.collection.immutable.::(1, Nil)
        |  val k = java.util.Comparator.naturalOrder[String]()
        |  val l = UpstreamLib.ping(1)
        |  val rx = "abc".r
        |  val mk = List(1, 2).mkString
        |  val p = Lib.prop
        |  def mapChannel(ch: java.nio.channels.FileChannel): java.nio.MappedByteBuffer =
        |    ch.map(java.nio.channels.FileChannel.MapMode.READ_ONLY, 0L, 0L)
        |  val nst = Lib.acceptNested(java.nio.channels.FileChannel.MapMode.READ_ONLY, new Outer.Inner())
        |  val wsObj = UpstreamLib.makeWorkspace()
        |  val wsVal = wsObj.workspace
        |  val jarObj = JarDep.makeNested()
        |  val jarVal = jarObj.label
        |  val mRes = Lib.meterAdd(new Meter(1.5))(2)
        |  val uRes = Lib.takeUnit(())
        |  val uid = OpaqueTypes.unwrap(OpaqueTypes.make(42L))
        |}
        |""".stripMargin
    val useFile = srcDir.resolve("Use.scala")
    val useBytes = useSource.getBytes(StandardCharsets.UTF_8)
    Files.write(useFile, useBytes)
    compileScala3(
      compilerJars,
      compilerJars ++ Seq(outDir, upstreamOutDir, depJar),
      outDir,
      Seq(useFile),
    )

    val positions = List(
      posOfToken(useSource, "sb.append(1)", "append"),
      posOfToken(useSource, "sb.append(\"hi\")", "append"),
      posOfToken(useSource, "Exists(\"hi\")", "Exists"),
      posOfToken(useSource, "new UnitTester(\"abc\")", "UnitTester"),
      posOfToken(useSource, "UnitTester(42)", "UnitTester"),
      posOfToken(useSource, "Lib.test(1)", "test"),
      posOfToken(useSource, "Lib.test(\"x\")", "test"),
      posOfToken(useSource, "Lib.inc(10)", "inc"),
      posOfToken(useSource, "Macros.mac(20)", "mac"),
      posOfToken(useSource, "suite.assertEquals(2, 2)", "assertEquals"),
      posOfToken(useSource, "assertEquals(1, 1)", "assertEquals"),
      posOfToken(useSource, "immutable.::(1, Nil)", "::"),
      posOfToken(useSource, "Comparator.naturalOrder", "naturalOrder"),
      posOfToken(useSource, "UpstreamLib.ping(1)", "ping"),
      posOfToken(useSource, "\"abc\".r", "r"),
      posOfToken(useSource, "List(1, 2).mkString", "mkString"),
      posOfToken(useSource, "Lib.prop", "prop"),
      posOfToken(
        useSource,
        "ch.map(java.nio.channels.FileChannel.MapMode.READ_ONLY",
        "map",
      ),
      posOfToken(useSource, "Lib.acceptNested(", "acceptNested"),
      posOfToken(useSource, "wsObj.workspace", "workspace"),
      posOfToken(useSource, "jarObj.label", "label"),
      posOfToken(useSource, "Lib.meterAdd(", "meterAdd"),
      posOfToken(useSource, "Lib.takeUnit(())", "takeUnit"),
      posOfToken(useSource, "OpaqueTypes.unwrap(", "unwrap"),
    )

    val md5 = ScalaCallsiteSelectionEvidence.md5Hex(useBytes)
    val sha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(useBytes)
    val docReq = ScalaCallsiteSelectionDocumentRequest(
      uri = useFile.toUri.toString,
      md5 = md5,
      sourceSha256 = sha256,
      positions = positions.asJava,
    )

    val provider = new Scala3TastySelectionProvider(AbsolutePath(wsDir))
    try {
      val cpEntries =
        (Seq(outDir, upstreamOutDir, depJar) ++ compilerJars).map(_.toString)
      val scalacOpts = List("-deprecation", "-Xfatal-warnings")
      val docRes = Await.result(
        provider.inspectDocument(
          docReq = docReq,
          docAbsPath = AbsolutePath(useFile),
          sourceText = useSource,
          verifiedMd5 = md5,
          verifiedSha256 = sha256,
          buildTargetId = "file:///ws?id=pilot",
          scalaVersion = scalaVersion,
          platform = "jvm",
          compilerJars = compilerJars,
          classpathEntries = cpEntries,
          compilerOptions = scalacOpts,
          outputRootPath = outDir,
          targetBaseDir = Some(wsDir),
          limits = ScalaCallsiteSelectionEvidence.effectiveLimits(null),
          cancelToken = EmptyCancelToken,
        ),
        60.seconds,
      )

      assertEquals(docRes.status, "AVAILABLE", clues(docRes.reason))
      assertEquals(docRes.md5, md5)
      assertEquals(docRes.sourceSha256, sha256)
      assert(docRes.compilerProduct != null)
      val prod = docRes.compilerProduct
      assertEquals(prod.buildTargetId, "file:///ws?id=pilot")
      assertEquals(prod.compilerVersion, scalaVersion)
      assertEquals(prod.sourceSha256, sha256)
      assert(prod.productPaths.asScala.contains("pilot/Use.tasty"))
      prod.productPaths.asScala.foreach { rel =>
        val actualSha = ScalaCallsiteSelectionEvidence.sha256Prefixed(
          Files.readAllBytes(outDir.resolve(rel))
        )
        assertEquals(prod.productSha256s.get(rel), actualSha)
      }
      assertEquals(
        prod.classpathHash,
        ScalaCallsiteSelectionEvidence.hashClasspathEntries(cpEntries),
      )
      assertEquals(
        prod.compilerOptionsHash,
        ScalaCallsiteSelectionEvidence.hashStringList(scalacOpts),
      )

      val results = docRes.results.asScala.toSeq
      assertEquals(results.size, positions.size)

      // 0: sb.append(1)
      val sbInt = results(0).selectedCallable
      assertEquals(results(0).status, "AVAILABLE", clues(results(0).reason))
      assertEquals(sbInt.ownerSymbol, "java/lang/StringBuilder#")
      assertEquals(sbInt.binaryOwner, "java/lang/StringBuilder")
      assertEquals(sbInt.memberName, "append")
      assertEquals(sbInt.erasedJvmDescriptor, "(I)Ljava/lang/StringBuilder;")
      assertEquals(sbInt.isJavaDefined, true)
      assertEquals(sbInt.origin.kind, "BOOTCLASSPATH_OR_JDK")
      assertEquals(sbInt.origin.jdkModule, "java.base")
      assertEquals(sbInt.receiver.relationshipKind, "EXACT_OWNER")

      // 1: sb.append("hi")
      val sbStr = results(1).selectedCallable
      assertEquals(results(1).status, "AVAILABLE", clues(results(1).reason))
      assertEquals(
        sbStr.erasedJvmDescriptor,
        "(Ljava/lang/String;)Ljava/lang/StringBuilder;",
      )
      assertNotEquals(sbInt.semanticdbSymbol, sbStr.semanticdbSymbol)

      // 2: Exists("hi") synthetic apply
      val existsCall = results(2).selectedCallable
      assertEquals(results(2).status, "AVAILABLE", clues(results(2).reason))
      assertEquals(existsCall.ownerSymbol, "pilot/Exists.")
      assertEquals(existsCall.binaryOwner, "pilot/Exists$")
      assertEquals(existsCall.memberName, "apply")
      assertEquals(existsCall.erasedJvmDescriptor, "(Ljava/lang/String;)Z")
      assertEquals(existsCall.isSyntheticApply, true)
      assertEquals(existsCall.isOwnerObject, true)

      // 3: new UnitTester("abc")
      val ctorStr = results(3).selectedCallable
      assertEquals(results(3).status, "AVAILABLE", clues(results(3).reason))
      assertEquals(ctorStr.ownerSymbol, "pilot/UnitTester#")
      assertEquals(ctorStr.binaryOwner, "pilot/UnitTester")
      assertEquals(ctorStr.memberName, "<init>")
      assertEquals(ctorStr.erasedJvmDescriptor, "(Ljava/lang/String;)V")
      assertEquals(ctorStr.isConstructor, true)

      // 4: Scala 3 universal apply UnitTester(42)
      val ctorInt = results(4).selectedCallable
      assertEquals(results(4).status, "AVAILABLE", clues(results(4).reason))
      assertEquals(ctorInt.ownerSymbol, "pilot/UnitTester#")
      assertEquals(ctorInt.binaryOwner, "pilot/UnitTester")
      assertEquals(ctorInt.memberName, "<init>")
      assertEquals(ctorInt.erasedJvmDescriptor, "(I)V")
      assertEquals(ctorInt.isConstructor, true)
      assertNotEquals(ctorStr.semanticdbSymbol, ctorInt.semanticdbSymbol)

      // 5 & 6: Lib.test(1) vs Lib.test("x")
      val testInt = results(5).selectedCallable
      val testStr = results(6).selectedCallable
      assertEquals(results(5).status, "AVAILABLE", clues(results(5).reason))
      assertEquals(results(6).status, "AVAILABLE", clues(results(6).reason))
      assertEquals(testInt.binaryOwner, "pilot/Lib$")
      assertEquals(testInt.erasedJvmDescriptor, "(I)I")
      assertEquals(testStr.erasedJvmDescriptor, "(Ljava/lang/String;)I")
      assertNotEquals(testInt.semanticdbSymbol, testStr.semanticdbSymbol)

      // 7: inline def Lib.inc(10) -> INLINE_EXPANDED
      assertEquals(results(7).status, "INLINE_EXPANDED", clues(results(7)))
      assertEquals(results(7).selectedCallable, null)

      // 8: macro Macros.mac(20) -> MACRO_EXPANDED
      assertEquals(results(8).status, "MACRO_EXPANDED", clues(results(8)))
      assertEquals(results(8).selectedCallable, null)

      // 9 & 10: subtype supertypeChain
      for (idx <- List(9, 10)) {
        val ae = results(idx).selectedCallable
        assertEquals(results(idx).status, "AVAILABLE", clues(results(idx)))
        assertEquals(ae.ownerSymbol, "pilot/AssertionsBase#")
        assertEquals(ae.receiver.ownerSymbol, "pilot/MySuite#")
        assertEquals(ae.receiver.relationshipKind, "SUBTYPE")
        assertEquals(
          ae.receiver.supertypeChain.asScala.toList,
          List(
            "pilot/MySuite#",
            "pilot/FunSuiteMid#",
            "pilot/AssertionsBase#",
          ),
        )
      }

      // 11 (P1-3): operator-named Scala 3 class :: encodes to $colon$colon
      val consCtor = results(11).selectedCallable
      assertEquals(results(11).status, "AVAILABLE", clues(results(11)))
      assertEquals(
        consCtor.binaryOwner,
        "scala/collection/immutable/$colon$colon",
      )
      assertEquals(consCtor.isConstructor, true)

      // 12 (P1-2): Java interface static method Comparator.naturalOrder
      val cmpCall = results(12).selectedCallable
      assertEquals(results(12).status, "AVAILABLE", clues(results(12)))
      assertEquals(cmpCall.ownerSymbol, "java/util/Comparator#")
      assertEquals(cmpCall.binaryOwner, "java/util/Comparator")
      assertEquals(cmpCall.isStatic, true)
      assertEquals(cmpCall.isOwnerInterface, true)
      assertEquals(cmpCall.isOwnerFinal, false)

      // 13 (P1-5): upstream workspace module class dir origin (.tasty -> $binaryOwner.class on JVM)
      val upCall = results(13).selectedCallable
      assertEquals(results(13).status, "AVAILABLE", clues(results(13)))
      assertEquals(upCall.binaryOwner, "pilot/UpstreamLib$")
      assertEquals(upCall.origin.kind, "WORKSPACE_CLASS_DIR")
      assertEquals(
        upCall.origin.containerPath,
        upstreamOutDir.toAbsolutePath.normalize().toString.replace('\\', '/'),
      )
      assertEquals(upCall.origin.entryPath, "pilot/UpstreamLib$.class")

      // 14: parameterless def StringOps#r (never "()L;", and .tasty -> .class on Scala 3.9+)
      val rxCall = results(14).selectedCallable
      assertEquals(results(14).status, "AVAILABLE", clues(results(14).reason))
      assertEquals(rxCall.memberName, "r")
      assertEquals(rxCall.erasedJvmDescriptor, "()Lscala/util/matching/Regex;")
      assertEquals(rxCall.origin.kind, "DEPENDENCY_JAR")
      assertEquals(rxCall.origin.entryPath, s"${rxCall.binaryOwner}.class")

      // 15: parameterless def IterableOnceOps#mkString (never "()L;", and .tasty -> .class on Scala 3.9+)
      val mkCall = results(15).selectedCallable
      assertEquals(results(15).status, "AVAILABLE", clues(results(15).reason))
      assertEquals(mkCall.memberName, "mkString")
      assertEquals(mkCall.erasedJvmDescriptor, "()Ljava/lang/String;")
      assertEquals(mkCall.origin.kind, "DEPENDENCY_JAR")
      assertEquals(mkCall.origin.entryPath, s"${mkCall.binaryOwner}.class")

      // 16: parameterless def returning Scala nested class Outer.Inner
      val propCall = results(16).selectedCallable
      assertEquals(results(16).status, "AVAILABLE", clues(results(16).reason))
      assertEquals(propCall.memberName, "prop")
      assertEquals(propCall.erasedJvmDescriptor, "()Lpilot/Outer$Inner;")

      // 17: Java static nested class parameter (FileChannel.MapMode -> FileChannel$MapMode, never $/)
      val mapCall = results(17).selectedCallable
      assertEquals(results(17).status, "AVAILABLE", clues(results(17).reason))
      assertEquals(mapCall.memberName, "map")
      assertEquals(
        mapCall.erasedJvmDescriptor,
        "(Ljava/nio/channels/FileChannel$MapMode;JJ)Ljava/nio/MappedByteBuffer;",
      )
      assert(!mapCall.erasedJvmDescriptor.contains("$/"))

      // 18: Scala method taking Java static nested class + Scala nested class and returning Scala nested class
      val acceptNestedCall = results(18).selectedCallable
      assertEquals(results(18).status, "AVAILABLE", clues(results(18).reason))
      assertEquals(
        acceptNestedCall.erasedJvmDescriptor,
        "(Ljava/nio/channels/FileChannel$MapMode;Lpilot/Outer$Inner;)Lpilot/Outer$Inner;",
      )
      assert(!acceptNestedCall.erasedJvmDescriptor.contains("$/"))

      // 19: parameterless def on nested workspace trait (UpstreamLib.tasty -> UpstreamLib$Workspace.class)
      val wsCall = results(19).selectedCallable
      assertEquals(results(19).status, "AVAILABLE", clues(results(19).reason))
      assertEquals(wsCall.binaryOwner, "pilot/UpstreamLib$Workspace")
      assertEquals(wsCall.erasedJvmDescriptor, "()Ljava/lang/String;")
      assertEquals(wsCall.origin.kind, "WORKSPACE_CLASS_DIR")
      assertEquals(wsCall.origin.entryPath, "pilot/UpstreamLib$Workspace.class")

      // 20: parameterless def on nested dependency JAR trait (JarDep.tasty -> JarDep$Nested.class)
      val jarCall = results(20).selectedCallable
      assertEquals(results(20).status, "AVAILABLE", clues(results(20).reason))
      assertEquals(jarCall.binaryOwner, "pilot/JarDep$Nested")
      assertEquals(jarCall.erasedJvmDescriptor, "()Ljava/lang/String;")
      assertEquals(jarCall.origin.kind, "DEPENDENCY_JAR")
      assertEquals(
        jarCall.origin.containerPath,
        depJar.toAbsolutePath.normalize().toString.replace('\\', '/'),
      )
      assertEquals(jarCall.origin.entryPath, "pilot/JarDep$Nested.class")

      // 21: derived value class + curried method + by-name parameter
      val meterCall = results(21).selectedCallable
      assertEquals(results(21).status, "AVAILABLE", clues(results(21).reason))
      assertEquals(meterCall.erasedJvmDescriptor, "(DLscala/Function0;)D")

      // 22: Unit parameter -> BoxedUnit, Unit return -> V
      val unitCall = results(22).selectedCallable
      assertEquals(results(22).status, "AVAILABLE", clues(results(22).reason))
      assertEquals(unitCall.erasedJvmDescriptor, "(Lscala/runtime/BoxedUnit;)V")

      // 23: opaque type erased to underlying primitive even outside defining scope
      val opaqueCall = results(23).selectedCallable
      assertEquals(results(23).status, "AVAILABLE", clues(results(23).reason))
      assertEquals(opaqueCall.erasedJvmDescriptor, "(J)J")

      // P1-7: indexed workspace stays strictly immutable (no .metals created)
      assert(!Files.exists(wsDir.resolve(".metals")))

      // P0-3: same-named file in another module must NOT cross-match Use.scala's .tasty
      val otherModFile = wsDir.resolve("other/src/main/scala/pilot/Use.scala")
      Files.createDirectories(otherModFile.getParent)
      Files.write(otherModFile, useBytes)
      val crossModReq = ScalaCallsiteSelectionDocumentRequest(
        uri = otherModFile.toUri.toString,
        md5 = md5,
        sourceSha256 = sha256,
        positions = ju.Collections.singletonList(positions.head),
      )
      val crossModRes = Await.result(
        provider.inspectDocument(
          docReq = crossModReq,
          docAbsPath = AbsolutePath(otherModFile),
          sourceText = useSource,
          verifiedMd5 = md5,
          verifiedSha256 = sha256,
          buildTargetId = "file:///ws?id=other",
          scalaVersion = scalaVersion,
          platform = "jvm",
          compilerJars = compilerJars,
          classpathEntries = cpEntries,
          compilerOptions = scalacOpts,
          outputRootPath = outDir,
          targetBaseDir = Some(wsDir.resolve("other")),
          limits = ScalaCallsiteSelectionEvidence.effectiveLimits(null),
          cancelToken = EmptyCancelToken,
        ),
        30.seconds,
      )
      assertEquals(crossModRes.status, "PRODUCT_ABSENT")

      // Negative control: PRODUCT_ABSENT for an uncompiled source file
      val uncompiledFile = srcDir.resolve("Uncompiled.scala")
      val uncompiledBytes =
        "package pilot\nobject Uncompiled { val x = 1 }\n".getBytes(
          StandardCharsets.UTF_8
        )
      Files.write(uncompiledFile, uncompiledBytes)
      val absentReq = ScalaCallsiteSelectionDocumentRequest(
        uri = uncompiledFile.toUri.toString,
        md5 = ScalaCallsiteSelectionEvidence.md5Hex(uncompiledBytes),
        sourceSha256 =
          ScalaCallsiteSelectionEvidence.sha256Prefixed(uncompiledBytes),
        positions = ju.Collections.singletonList(new l.Position(1, 20)),
      )
      val absentRes = Await.result(
        provider.inspectDocument(
          docReq = absentReq,
          docAbsPath = AbsolutePath(uncompiledFile),
          sourceText = new String(uncompiledBytes, StandardCharsets.UTF_8),
          verifiedMd5 = absentReq.md5,
          verifiedSha256 = absentReq.sourceSha256,
          buildTargetId = "file:///ws?id=pilot",
          scalaVersion = scalaVersion,
          platform = "jvm",
          compilerJars = compilerJars,
          classpathEntries = cpEntries,
          compilerOptions = scalacOpts,
          outputRootPath = outDir,
          targetBaseDir = Some(wsDir),
          limits = ScalaCallsiteSelectionEvidence.effectiveLimits(null),
          cancelToken = EmptyCancelToken,
        ),
        30.seconds,
      )
      assertEquals(absentRes.status, "PRODUCT_ABSENT")
      assertEquals(absentRes.compilerProduct, null)
    } finally {
      provider.cancel()
    }
  }

  /**
   * Corrupt the `ASTs` section payload of a valid `.tasty` file in-place while
   * keeping the header, name table, and `Positions` section intact so
   * `extractTastySourcePath` still matches the file while `ReadTasty` fails.
   */
  private def corruptTastyAstsSection(bytes: Array[Byte]): Array[Byte] = {
    val copy = bytes.clone()
    var idx = 4
    def readNat(): Int = {
      var r = 0
      var b = 0
      while ({
        b = copy(idx) & 0xff
        idx += 1
        r = (r << 7) | (b & 0x7f)
        (b & 0x80) == 0
      }) ()
      r
    }
    readNat(); readNat(); readNat()
    val toolingLen = readNat()
    idx += toolingLen + 16
    val nameTableLen = readNat()
    val nameTableEnd = idx + nameTableLen
    val utf8Names = scala.collection.mutable.ArrayBuffer.empty[Option[String]]
    while (idx < nameTableEnd) {
      val tag = copy(idx) & 0xff
      idx += 1
      val entryLen = readNat()
      if (tag == 1) {
        utf8Names += Some(
          new String(copy, idx, entryLen, StandardCharsets.UTF_8)
        )
      } else {
        utf8Names += None
      }
      idx += entryLen
    }
    var corrupted = false
    while (idx < copy.length && !corrupted) {
      val secNameRef = readNat()
      val secLen = readNat()
      val secStart = idx
      if (
        secNameRef >= 0 && secNameRef < utf8Names.length &&
        utf8Names(secNameRef).contains("ASTs")
      ) {
        var i = 0
        while (i < secLen) {
          copy(secStart + i) = 0xff.toByte
          i += 1
        }
        corrupted = true
      }
      idx = secStart + secLen
    }
    assert(corrupted, "Failed to locate ASTs section in .tasty binary")
    copy
  }

  private def invokeBridgeInspectBatchDirect(
      compilerJars: Seq[Path],
      batchJson: String,
  ): String = {
    val stream =
      classOf[Scala3TastySelectionProvider].getResourceAsStream(
        "/scala3-tasty-bridge.jar"
      )
    assert(stream != null, "/scala3-tasty-bridge.jar resource missing")
    val bridgeJar =
      Files.createTempFile("test-scala3-tasty-bridge-direct-", ".jar")
    try {
      Files.copy(
        stream,
        bridgeJar,
        java.nio.file.StandardCopyOption.REPLACE_EXISTING,
      )
      stream.close()
      val urls = (bridgeJar +: compilerJars).map(_.toUri.toURL).toArray
      val cl = new URLClassLoader(urls, ClassLoader.getPlatformClassLoader())
      val prevCl = Thread.currentThread().getContextClassLoader
      Thread.currentThread().setContextClassLoader(cl)
      try {
        val cls = Class.forName(
          "scala.meta.internal.metals.tastybridge.CodehopTastyBridge",
          true,
          cl,
        )
        val m = cls.getMethod("inspectBatch", classOf[String])
        m.invoke(null, batchJson).asInstanceOf[String]
      } finally {
        Thread.currentThread().setContextClassLoader(prevCl)
        cl.close()
      }
    } finally {
      Files.deleteIfExists(bridgeJar)
    }
  }

  private def runScala3BatchAndIsolationCheck(scalaVersion: String): Unit = {
    val gson = new Gson()
    val tmpRoot =
      Files.createTempDirectory(s"metals-tasty-batch-$scalaVersion-")
    val wsDir = tmpRoot.resolve("ws")
    val srcDir = wsDir.resolve("src/main/scala/batch")
    val outDir = tmpRoot.resolve("classes")
    Files.createDirectories(srcDir)

    val compilerJars = resolveScala3CompilerJars(scalaVersion)

    val macrosSource =
      """package batch
        |import scala.quoted.*
        |object BatchMacros {
        |  inline def mac(x: Int): Int = ${ macImpl('x) }
        |  def macImpl(x: Expr[Int])(using Quotes): Expr[Int] = '{ $x + 2 }
        |}
        |""".stripMargin
    val macrosFile = srcDir.resolve("BatchMacros.scala")
    Files.writeString(macrosFile, macrosSource, StandardCharsets.UTF_8)
    compileScala3(compilerJars, compilerJars, outDir, Seq(macrosFile))

    val alphaSource =
      """package batch
        |object AlphaExists {
        |  def apply(s: String): Boolean = s.nonEmpty
        |}
        |class AlphaBox(val label: String) {
        |  def this(n: Int) = this(n.toString)
        |}
        |object AlphaHelper {
        |  def compute(x: Int): Int = x * 2
        |  def compute(s: String): Int = s.length
        |  inline def inc(x: Int): Int = x + 1
        |}
        |def topLevelCall(): Int = AlphaHelper.compute(7)
        |object AlphaUse {
        |  val sb = new java.lang.StringBuilder()
        |  val a = sb.append(1)
        |  val b = sb.append("hi")
        |  val c = AlphaExists("ok")
        |  val d = new AlphaBox("abc")
        |  val d2 = AlphaBox(42)
        |  val e = AlphaHelper.compute(1)
        |  val f = AlphaHelper.compute("xyz")
        |  val g = AlphaHelper.inc(10)
        |  val h = BatchMacros.mac(20)
        |  val plain = 123
        |}
        |""".stripMargin
    val betaSource =
      """package batch
        |class BetaBox(val value: Int)
        |object BetaHelper {
        |  def id[T](x: T): T = x
        |  def check(cond: Boolean, clue: String = "default"): Unit = ()
        |  def checkGen[A](x: A, clue: String = "default"): A = x
        |  final class ApplyHelper {
        |    def apply(x: Int): Int = x + 1
        |  }
        |  def lift[A]: ApplyHelper = new ApplyHelper()
        |  def plainLift: ApplyHelper = new ApplyHelper()
        |  final class Box(val x: Int)
        |  object Box {
        |    def apply(x: Int): Box = new Box(x)
        |  }
        |}
        |object BetaUse {
        |  def checkLocal(cond: Boolean, clue: String = "local"): Unit = ()
        |  def liftLocal[A]: BetaHelper.ApplyHelper = new BetaHelper.ApplyHelper()
        |  val fn: Int => Int = (x: Int) => x + 1
        |  def runFnParam(f: Int => Int): Int = f(1)
        |  val a = AlphaHelper.compute(99)
        |  val b = new BetaBox(5)
        |  val c = BetaHelper.id[String]("hello")
        |  val d = List(1, 2).mkString
        |  val e = "abc".r
        |  val f = topLevelCall()
        |  val g = BetaHelper.check(true)
        |  val g2 = checkLocal(true)
        |  val g3 = BetaHelper.checkGen(1)
        |  val h = BetaHelper.lift[String](42)
        |  val h2 = liftLocal[String](42)
        |  val h3 = BetaHelper.plainLift(42)
        |  val p1 = BetaHelper.Box(1)
        |  val p2 = fn(1)
        |  val getter = BetaHelper.plainLift
        |  def property(k: String) = sys.props(k)
        |  def variable(k: String) = sys.env(k)
        |}
        |""".stripMargin
    val singleSource =
      """package batch
        |object SingleOnly {
        |  val x = AlphaHelper.compute(5)
        |}
        |""".stripMargin
    val brokenSource =
      """package batch
        |object BrokenDoc {
        |  val x = AlphaHelper.compute(11)
        |}
        |""".stripMargin
    val uncompiledSource =
      """package batch
        |object UncompiledBatch {
        |  val x = 1
        |}
        |""".stripMargin

    val alphaFile = srcDir.resolve("Alpha.scala")
    val betaFile = srcDir.resolve("Beta.scala")
    val singleFile = srcDir.resolve("SingleOnly.scala")
    val brokenFile = srcDir.resolve("BrokenDoc.scala")
    val uncompiledFile = srcDir.resolve("UncompiledBatch.scala")

    val alphaBytes = alphaSource.getBytes(StandardCharsets.UTF_8)
    val betaBytes = betaSource.getBytes(StandardCharsets.UTF_8)
    val singleBytes = singleSource.getBytes(StandardCharsets.UTF_8)
    val brokenBytes = brokenSource.getBytes(StandardCharsets.UTF_8)
    val uncompiledBytes = uncompiledSource.getBytes(StandardCharsets.UTF_8)

    Files.write(alphaFile, alphaBytes)
    Files.write(betaFile, betaBytes)
    Files.write(singleFile, singleBytes)
    Files.write(brokenFile, brokenBytes)
    Files.write(uncompiledFile, uncompiledBytes)

    compileScala3(
      compilerJars,
      compilerJars :+ outDir,
      outDir,
      Seq(alphaFile, betaFile, singleFile, brokenFile),
    )

    val alphaPositions = List(
      posOfToken(alphaSource, "sb.append(1)", "append"),
      posOfToken(alphaSource, "sb.append(\"hi\")", "append"),
      posOfToken(alphaSource, "AlphaExists(\"ok\")", "AlphaExists"),
      posOfToken(alphaSource, "new AlphaBox(\"abc\")", "new"),
      posOfToken(alphaSource, "new AlphaBox(\"abc\")", "AlphaBox"),
      posOfToken(alphaSource, "AlphaBox(42)", "AlphaBox"),
      posOfToken(alphaSource, "AlphaHelper.compute(1)", "compute"),
      posOfToken(alphaSource, "AlphaHelper.compute(\"xyz\")", "compute"),
      posOfToken(alphaSource, "AlphaHelper.inc(10)", "inc"),
      posOfToken(alphaSource, "BatchMacros.mac(20)", "mac"),
      posOfToken(alphaSource, "AlphaHelper.compute(7)", "compute"),
      posOfToken(alphaSource, "val plain = 123", "123"),
    )
    val betaPositions = List(
      posOfToken(betaSource, "AlphaHelper.compute(99)", "compute"),
      posOfToken(betaSource, "new BetaBox(5)", "BetaBox"),
      posOfToken(betaSource, "BetaHelper.id[String](\"hello\")", "id"),
      posOfToken(betaSource, "List(1, 2).mkString", "mkString"),
      posOfToken(betaSource, "\"abc\".r", "r"),
      posOfToken(betaSource, "topLevelCall()", "topLevelCall"),
      posOfToken(betaSource, "BetaHelper.check(true)", "check"),
      posOfToken(betaSource, "checkLocal(true)", "checkLocal"),
      posOfToken(betaSource, "BetaHelper.checkGen(1)", "checkGen"),
      posOfToken(betaSource, "BetaHelper.lift[String](42)", "lift"),
      posOfToken(betaSource, "liftLocal[String](42)", "liftLocal"),
      posOfToken(betaSource, "BetaHelper.plainLift(42)", "plainLift"),
      posOfToken(betaSource, "BetaHelper.Box(1)", "Box"),
      posOfToken(betaSource, "val p2 = fn(1)", "fn"),
      posOfToken(betaSource, "runFnParam(f: Int => Int): Int = f(1)", "f(1)"),
      posOfToken(betaSource, "val getter = BetaHelper.plainLift", "plainLift"),
      posOfToken(betaSource, "sys.props(k)", "props"),
      posOfToken(betaSource, "sys.env(k)", "env"),
    )
    val singlePositions = List(
      posOfToken(singleSource, "AlphaHelper.compute(5)", "compute")
    )
    val brokenPositions = List(
      posOfToken(brokenSource, "AlphaHelper.compute(11)", "compute")
    )
    val uncompiledPositions = List(
      posOfToken(uncompiledSource, "val x = 1", "1")
    )

    def makeInput(
        file: Path,
        source: String,
        bytes: Array[Byte],
        positions: List[l.Position],
    ): Scala3TastySelectionProvider.BatchDocumentInput = {
      val md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes)
      val sha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes)
      Scala3TastySelectionProvider.BatchDocumentInput(
        docReq = ScalaCallsiteSelectionDocumentRequest(
          uri = file.toUri.toString,
          md5 = md5,
          sourceSha256 = sha256,
          positions = positions.asJava,
        ),
        docAbsPath = AbsolutePath(file),
        sourceText = source,
        verifiedMd5 = md5,
        verifiedSha256 = sha256,
      )
    }

    val alphaIn = makeInput(alphaFile, alphaSource, alphaBytes, alphaPositions)
    val betaIn = makeInput(betaFile, betaSource, betaBytes, betaPositions)
    val singleIn =
      makeInput(singleFile, singleSource, singleBytes, singlePositions)
    val brokenIn =
      makeInput(brokenFile, brokenSource, brokenBytes, brokenPositions)
    val uncompiledIn = makeInput(
      uncompiledFile,
      uncompiledSource,
      uncompiledBytes,
      uncompiledPositions,
    )

    val cpEntries = (Seq(outDir) ++ compilerJars).map(_.toString)
    val scalacOpts = List("-deprecation")
    val defaultLimits = ScalaCallsiteSelectionEvidence.effectiveLimits(null)

    val provider = new Scala3TastySelectionProvider(AbsolutePath(wsDir))
    try {
      // 1. Multi-document batch vs single-doc exact bit-for-bit parity
      val batchInputs = Seq(alphaIn, uncompiledIn, betaIn, singleIn)
      val batchResults = Await.result(
        provider.inspectBatch(
          docs = batchInputs,
          buildTargetId = "file:///ws?id=batch",
          scalaVersion = scalaVersion,
          platform = "jvm",
          compilerJars = compilerJars,
          classpathEntries = cpEntries,
          compilerOptions = scalacOpts,
          outputRootPath = outDir,
          targetBaseDir = Some(wsDir),
          limits = defaultLimits,
          cancelToken = EmptyCancelToken,
        ),
        60.seconds,
      )
      assertEquals(batchResults.size, batchInputs.size)

      val singleResults = batchInputs.map { in =>
        Await.result(
          provider.inspectDocument(
            docReq = in.docReq,
            docAbsPath = in.docAbsPath,
            sourceText = in.sourceText,
            verifiedMd5 = in.verifiedMd5,
            verifiedSha256 = in.verifiedSha256,
            buildTargetId = "file:///ws?id=batch",
            scalaVersion = scalaVersion,
            platform = "jvm",
            compilerJars = compilerJars,
            classpathEntries = cpEntries,
            compilerOptions = scalacOpts,
            outputRootPath = outDir,
            targetBaseDir = Some(wsDir),
            limits = defaultLimits,
            cancelToken = EmptyCancelToken,
          ),
          60.seconds,
        )
      }

      batchInputs.indices.foreach { i =>
        assertEquals(batchResults(i).uri, batchInputs(i).docReq.uri)
        assertEquals(
          gson.toJson(batchResults(i)),
          gson.toJson(singleResults(i)),
          clues(
            s"Mismatch for doc $i (${batchInputs(i).docReq.uri}) on Scala $scalaVersion"
          ),
        )
      }
      assertEquals(batchResults(0).status, "AVAILABLE")
      assertEquals(batchResults(1).status, "PRODUCT_ABSENT")
      assertEquals(batchResults(2).status, "AVAILABLE")
      assertEquals(batchResults(3).status, "AVAILABLE")

      // Verify specific key assertions in Alpha and Beta
      val alphaPosRes = batchResults(0).results.asScala.toSeq
      assertEquals(alphaPosRes(2).selectedCallable.isSyntheticApply, true)
      assertEquals(alphaPosRes(4).status, "AVAILABLE", clues(alphaPosRes(4)))
      assertEquals(
        alphaPosRes(4).selectedCallable.isConstructor,
        true,
      ) // 'new AlphaBox("abc")' at AlphaBox
      assertEquals(
        alphaPosRes(4).selectedCallable.erasedJvmDescriptor,
        "(Ljava/lang/String;)V",
      )
      assertEquals(alphaPosRes(5).status, "AVAILABLE", clues(alphaPosRes(5)))
      assertEquals(
        alphaPosRes(5).selectedCallable.isConstructor,
        true,
      ) // universal apply 'AlphaBox(42)'
      assertEquals(alphaPosRes(5).selectedCallable.erasedJvmDescriptor, "(I)V")
      assertNotEquals(
        alphaPosRes(4).selectedCallable.semanticdbSymbol,
        alphaPosRes(5).selectedCallable.semanticdbSymbol,
      )
      assertEquals(alphaPosRes(8).status, "INLINE_EXPANDED")
      assertEquals(alphaPosRes(9).status, "MACRO_EXPANDED")
      assertEquals(alphaPosRes(10).selectedCallable.memberName, "compute")
      assertEquals(alphaPosRes(11).status, "UNAVAILABLE")
      assertEquals(alphaPosRes(11).reason, "NO_CALLSITE_AT_POSITION")

      val betaPosRes = batchResults(2).results.asScala.toSeq
      assertEquals(
        betaPosRes(0).selectedCallable.binaryOwner,
        "batch/AlphaHelper$",
      )
      assertEquals(betaPosRes(1).selectedCallable.isConstructor, true)
      assertEquals(betaPosRes(2).selectedCallable.memberName, "id")
      assertEquals(betaPosRes(3).selectedCallable.memberName, "mkString")
      assertEquals(betaPosRes(4).selectedCallable.memberName, "r")
      assertEquals(betaPosRes(5).selectedCallable.memberName, "topLevelCall")
      // Bug A: default-argument getters must not cause AMBIGUOUS
      assertEquals(betaPosRes(6).status, "AVAILABLE", clues(betaPosRes(6)))
      assertEquals(betaPosRes(6).selectedCallable.memberName, "check")
      assertEquals(betaPosRes(7).status, "AVAILABLE", clues(betaPosRes(7)))
      assertEquals(betaPosRes(7).selectedCallable.memberName, "checkLocal")
      assertEquals(betaPosRes(8).status, "AVAILABLE", clues(betaPosRes(8)))
      assertEquals(betaPosRes(8).selectedCallable.memberName, "checkGen")
      // The requested token names a parameterless producer. The arguments
      // belong to apply on its result, including after type application.
      List(9, 10, 11, 16, 17).foreach { i =>
        val row = betaPosRes(i)
        assertEquals(row.status, "AVAILABLE", clues(row))
        assertEquals(row.selectedCallable.memberName, "apply")
        assertEquals(row.selectedCallable.isSyntheticApply, true)
        assert(
          row.expressionRange.getEnd.getCharacter > row.tokenRange.getEnd.getCharacter
        )
      }
      assertEquals(betaPosRes(15).selectedCallable.memberName, "plainLift")
      // Positive controls: companion object apply & val/param Function1.apply still resolve to apply
      assertEquals(betaPosRes(12).status, "AVAILABLE", clues(betaPosRes(12)))
      assertEquals(betaPosRes(12).selectedCallable.memberName, "apply")
      assertEquals(betaPosRes(12).selectedCallable.isSyntheticApply, true)
      assertEquals(
        betaPosRes(12).selectedCallable.binaryOwner,
        "batch/BetaHelper$Box$",
      )
      assertEquals(betaPosRes(13).status, "AVAILABLE", clues(betaPosRes(13)))
      assertEquals(betaPosRes(13).selectedCallable.memberName, "apply")
      assertEquals(betaPosRes(13).selectedCallable.isSyntheticApply, true)
      assertEquals(
        betaPosRes(13).selectedCallable.binaryOwner,
        "scala/Function1",
      )
      assertEquals(betaPosRes(14).status, "AVAILABLE", clues(betaPosRes(14)))
      assertEquals(betaPosRes(14).selectedCallable.memberName, "apply")
      assertEquals(betaPosRes(14).selectedCallable.isSyntheticApply, true)
      assertEquals(
        betaPosRes(14).selectedCallable.binaryOwner,
        "scala/Function1",
      )

      // 2. Position-filtering parity: each single-position query matches full-doc query bit-for-bit
      alphaPositions.zipWithIndex.foreach { case (pos, posIdx) =>
        val singlePosIn = alphaIn.copy(
          docReq =
            alphaIn.docReq.copy(positions = ju.Collections.singletonList(pos))
        )
        val filteredBatchRes = Await.result(
          provider.inspectBatch(
            docs = Seq(singlePosIn),
            buildTargetId = "file:///ws?id=batch",
            scalaVersion = scalaVersion,
            platform = "jvm",
            compilerJars = compilerJars,
            classpathEntries = cpEntries,
            compilerOptions = scalacOpts,
            outputRootPath = outDir,
            targetBaseDir = Some(wsDir),
            limits = defaultLimits,
            cancelToken = EmptyCancelToken,
          ),
          60.seconds,
        )
        assertEquals(filteredBatchRes.size, 1)
        assertEquals(filteredBatchRes.head.status, "AVAILABLE")
        assertEquals(filteredBatchRes.head.results.size(), 1)
        assertEquals(
          gson.toJson(filteredBatchRes.head.results.get(0)),
          gson.toJson(alphaPosRes(posIdx)),
          clues(
            s"Position-filtered mismatch at index $posIdx ($pos) on Scala $scalaVersion"
          ),
        )
      }

      // 3. Per-doc maxProducts bound in inspectBatch (Alpha has >1 .tasty files, SingleOnly has 1)
      val boundedLimits = defaultLimits.copy(maxProducts = 1)
      val boundedRes = Await.result(
        provider.inspectBatch(
          docs = Seq(alphaIn, singleIn),
          buildTargetId = "file:///ws?id=batch",
          scalaVersion = scalaVersion,
          platform = "jvm",
          compilerJars = compilerJars,
          classpathEntries = cpEntries,
          compilerOptions = scalacOpts,
          outputRootPath = outDir,
          targetBaseDir = Some(wsDir),
          limits = boundedLimits,
          cancelToken = EmptyCancelToken,
        ),
        60.seconds,
      )
      assertEquals(boundedRes(0).status, "UNAVAILABLE")
      assertEquals(boundedRes(0).reason, "PRODUCT_BOUND")
      assertEquals(boundedRes(1).status, "AVAILABLE")
      assertEquals(gson.toJson(boundedRes(1)), gson.toJson(singleResults(3)))

      // 4. Per-document error isolation via Scala3TastySelectionProvider.inspectBatch:
      //    Corrupt BrokenDoc.tasty's ASTs section (keeping Positions intact so discovery matches it).
      //    No mtime bump needed: tastySourceCache uses full-precision BasicFileAttributes + fileKey
      //    and productSha256s are computed freshly on matched products.
      val brokenTasty = outDir.resolve("batch/BrokenDoc.tasty")
      val brokenTastyOrig = Files.readAllBytes(brokenTasty)
      val brokenTastyCorrupt = corruptTastyAstsSection(brokenTastyOrig)
      Files.write(brokenTasty, brokenTastyCorrupt)

      val isolatedRes = Await.result(
        provider.inspectBatch(
          docs = Seq(alphaIn, brokenIn, betaIn),
          buildTargetId = "file:///ws?id=batch",
          scalaVersion = scalaVersion,
          platform = "jvm",
          compilerJars = compilerJars,
          classpathEntries = cpEntries,
          compilerOptions = scalacOpts,
          outputRootPath = outDir,
          targetBaseDir = Some(wsDir),
          limits = defaultLimits,
          cancelToken = EmptyCancelToken,
        ),
        60.seconds,
      )
      assertEquals(isolatedRes.size, 3)
      assertEquals(
        isolatedRes(0).status,
        "AVAILABLE",
        clues(isolatedRes(0).reason),
      )
      assertEquals(gson.toJson(isolatedRes(0)), gson.toJson(singleResults(0)))
      assertEquals(isolatedRes(1).status, "UNAVAILABLE")
      assert(isolatedRes(1).reason != null && isolatedRes(1).reason.nonEmpty)
      assertEquals(isolatedRes(1).compilerProduct, null)
      assertEquals(
        isolatedRes(2).status,
        "AVAILABLE",
        clues(isolatedRes(2).reason),
      )
      assertEquals(gson.toJson(isolatedRes(2)), gson.toJson(singleResults(2)))

      // 5. Direct bridge inspectBatch tests:
      //    (a) truncated garbage .tasty file isolation
      //    (b) duplicate .tasty file collision guard across two docs
      val truncatedTasty = outDir.resolve("corruptpkg/Truncated.tasty")
      Files.createDirectories(truncatedTasty.getParent)
      Files.write(truncatedTasty, Array[Byte](1, 2, 3, 4, 5, 6, 7, 8))

      def makeDirectDocObj(
          uri: String,
          source: String,
          tastyFiles: Seq[Path],
          positions: List[l.Position],
      ): JsonObject = {
        val o = new JsonObject()
        o.addProperty("uri", uri)
        o.addProperty("sourceText", source)
        val tArr = new JsonArray()
        tastyFiles.foreach(p => tArr.add(p.toAbsolutePath.normalize().toString))
        o.add("tastyFiles", tArr)
        val pArr = new JsonArray()
        positions.foreach { p =>
          val po = new JsonObject()
          po.addProperty("line", p.getLine)
          po.addProperty("character", p.getCharacter)
          pArr.add(po)
        }
        o.add("positions", pArr)
        o
      }

      def makeDirectBatchJson(
          docObjs: Seq[JsonObject],
          timeoutMs: Long = 30000L,
      ): String = {
        val root = new JsonObject()
        root.addProperty("platform", "jvm")
        val cpArr = new JsonArray()
        cpEntries.foreach(cpArr.add)
        root.add("classpath", cpArr)
        root.addProperty(
          "outputRoot",
          outDir.toAbsolutePath.normalize().toString.replace('\\', '/'),
        )
        root.addProperty(
          "workspaceRoot",
          wsDir.toAbsolutePath.normalize().toString.replace('\\', '/'),
        )
        root.addProperty("timeoutMs", timeoutMs)
        val docsArr = new JsonArray()
        docObjs.foreach(docsArr.add)
        root.add("documents", docsArr)
        root.toString
      }

      val singleTasty = outDir.resolve("batch/SingleOnly.tasty")
      val betaTasty = outDir.resolve("batch/BetaUse.tasty")

      // (5a) Truncated garbage .tasty in batch -> only truncated doc fails
      val truncResp = JsonParser
        .parseString(
          invokeBridgeInspectBatchDirect(
            compilerJars,
            makeDirectBatchJson(
              Seq(
                makeDirectDocObj(
                  singleIn.docReq.uri,
                  singleSource,
                  Seq(singleTasty),
                  singlePositions,
                ),
                makeDirectDocObj(
                  "file:///ws/src/main/scala/batch/Truncated.scala",
                  "package batch\nobject Truncated\n",
                  Seq(truncatedTasty),
                  List(new l.Position(0, 0)),
                ),
                makeDirectDocObj(
                  betaIn.docReq.uri,
                  betaSource,
                  Seq(
                    outDir.resolve("batch/BetaBox.tasty"),
                    outDir.resolve("batch/BetaHelper.tasty"),
                    betaTasty,
                  ),
                  betaPositions,
                ),
              )
            ),
          )
        )
        .getAsJsonObject
      assertEquals(truncResp.get("status").getAsString, "AVAILABLE")
      val truncDocs = truncResp.getAsJsonArray("documents")
      assertEquals(truncDocs.size(), 3)
      assertEquals(
        truncDocs.get(0).getAsJsonObject.get("status").getAsString,
        "AVAILABLE",
        clues(truncResp.toString),
      )
      assertEquals(
        truncDocs.get(1).getAsJsonObject.get("status").getAsString,
        "UNAVAILABLE",
      )
      assertEquals(
        truncDocs.get(2).getAsJsonObject.get("status").getAsString,
        "AVAILABLE",
      )

      // (5b) Duplicate .tasty collision guard -> colliding docs fail cleanly, healthy sibling succeeds
      val collideResp = JsonParser
        .parseString(
          invokeBridgeInspectBatchDirect(
            compilerJars,
            makeDirectBatchJson(
              Seq(
                makeDirectDocObj(
                  singleIn.docReq.uri,
                  singleSource,
                  Seq(singleTasty),
                  singlePositions,
                ),
                makeDirectDocObj(
                  "file:///ws/src/main/scala/batch/DuplicateClaimant.scala",
                  singleSource,
                  Seq(singleTasty),
                  singlePositions,
                ),
                makeDirectDocObj(
                  betaIn.docReq.uri,
                  betaSource,
                  Seq(
                    outDir.resolve("batch/BetaBox.tasty"),
                    outDir.resolve("batch/BetaHelper.tasty"),
                    betaTasty,
                  ),
                  betaPositions,
                ),
              )
            ),
          )
        )
        .getAsJsonObject
      assertEquals(collideResp.get("status").getAsString, "AVAILABLE")
      val collideDocs = collideResp.getAsJsonArray("documents")
      assertEquals(collideDocs.size(), 3)
      assertEquals(
        collideDocs.get(0).getAsJsonObject.get("status").getAsString,
        "AMBIGUOUS_TREE",
      )
      assertEquals(
        collideDocs.get(0).getAsJsonObject.get("reason").getAsString,
        "DUPLICATE_TASTY_FILE_IN_BATCH",
      )
      assertEquals(
        collideDocs.get(1).getAsJsonObject.get("status").getAsString,
        "AMBIGUOUS_TREE",
      )
      assertEquals(
        collideDocs.get(1).getAsJsonObject.get("reason").getAsString,
        "DUPLICATE_TASTY_FILE_IN_BATCH",
      )
      assertEquals(
        collideDocs.get(2).getAsJsonObject.get("status").getAsString,
        "AVAILABLE",
      )

      // (5c) P1-2: symlink alias canonical path collision guard
      val aliasDir = tmpRoot.resolve("alias-classes")
      Files.createSymbolicLink(aliasDir, outDir)
      val singleAliasTasty = aliasDir.resolve("batch/SingleOnly.tasty")
      val symlinkCollideResp = JsonParser
        .parseString(
          invokeBridgeInspectBatchDirect(
            compilerJars,
            makeDirectBatchJson(
              Seq(
                makeDirectDocObj(
                  singleIn.docReq.uri,
                  singleSource,
                  Seq(singleTasty),
                  singlePositions,
                ),
                makeDirectDocObj(
                  "file:///ws/src/main/scala/batch/SymlinkAlias.scala",
                  singleSource,
                  Seq(singleAliasTasty),
                  singlePositions,
                ),
                makeDirectDocObj(
                  betaIn.docReq.uri,
                  betaSource,
                  Seq(
                    outDir.resolve("batch/BetaBox.tasty"),
                    outDir.resolve("batch/BetaHelper.tasty"),
                    betaTasty,
                  ),
                  betaPositions,
                ),
              )
            ),
          )
        )
        .getAsJsonObject
      assertEquals(symlinkCollideResp.get("status").getAsString, "AVAILABLE")
      val symlinkCollideDocs = symlinkCollideResp.getAsJsonArray("documents")
      assertEquals(symlinkCollideDocs.size(), 3)
      assertEquals(
        symlinkCollideDocs.get(0).getAsJsonObject.get("status").getAsString,
        "AMBIGUOUS_TREE",
      )
      assertEquals(
        symlinkCollideDocs.get(0).getAsJsonObject.get("reason").getAsString,
        "DUPLICATE_TASTY_FILE_IN_BATCH",
      )
      assertEquals(
        symlinkCollideDocs.get(1).getAsJsonObject.get("status").getAsString,
        "AMBIGUOUS_TREE",
      )
      assertEquals(
        symlinkCollideDocs.get(1).getAsJsonObject.get("reason").getAsString,
        "DUPLICATE_TASTY_FILE_IN_BATCH",
      )
      assertEquals(
        symlinkCollideDocs.get(2).getAsJsonObject.get("status").getAsString,
        "AVAILABLE",
      )

      // (5d) P1-2: Foo.tasty vs Foo$.tasty trailing-`$` className collision guard
      val dollarTasty = outDir.resolve("batch/SingleOnly$.tasty")
      Files.copy(singleTasty, dollarTasty)
      try {
        val dollarCollideResp = JsonParser
          .parseString(
            invokeBridgeInspectBatchDirect(
              compilerJars,
              makeDirectBatchJson(
                Seq(
                  makeDirectDocObj(
                    singleIn.docReq.uri,
                    singleSource,
                    Seq(singleTasty),
                    singlePositions,
                  ),
                  makeDirectDocObj(
                    "file:///ws/src/main/scala/batch/SingleOnlyDollar.scala",
                    singleSource,
                    Seq(dollarTasty),
                    singlePositions,
                  ),
                  makeDirectDocObj(
                    betaIn.docReq.uri,
                    betaSource,
                    Seq(
                      outDir.resolve("batch/BetaBox.tasty"),
                      outDir.resolve("batch/BetaHelper.tasty"),
                      betaTasty,
                    ),
                    betaPositions,
                  ),
                )
              ),
            )
          )
          .getAsJsonObject
        assertEquals(dollarCollideResp.get("status").getAsString, "AVAILABLE")
        val dollarCollideDocs = dollarCollideResp.getAsJsonArray("documents")
        assertEquals(dollarCollideDocs.size(), 3)
        assertEquals(
          dollarCollideDocs.get(0).getAsJsonObject.get("status").getAsString,
          "AMBIGUOUS_TREE",
        )
        assertEquals(
          dollarCollideDocs.get(0).getAsJsonObject.get("reason").getAsString,
          "DUPLICATE_TASTY_FILE_IN_BATCH",
        )
        assertEquals(
          dollarCollideDocs.get(1).getAsJsonObject.get("status").getAsString,
          "AMBIGUOUS_TREE",
        )
        assertEquals(
          dollarCollideDocs.get(1).getAsJsonObject.get("reason").getAsString,
          "DUPLICATE_TASTY_FILE_IN_BATCH",
        )
        assertEquals(
          dollarCollideDocs.get(2).getAsJsonObject.get("status").getAsString,
          "AVAILABLE",
        )
      } finally {
        Files.deleteIfExists(dollarTasty)
      }

      // (5e) P0-1: Multi-unit document timeout fails closed to TIMEOUT, never AVAILABLE
      val alphaTastyPaths =
        singleResults(0).compilerProduct.productPaths.asScala
          .map(outDir.resolve)
          .toSeq
      assert(alphaTastyPaths.size > 1, clues(alphaTastyPaths))
      val betaTastyPaths = Seq(
        outDir.resolve("batch/BetaBox.tasty"),
        outDir.resolve("batch/BetaHelper.tasty"),
        betaTasty,
      )
      for (tinyTimeoutMs <- Seq(0L, 1L)) {
        val timeoutResp = JsonParser
          .parseString(
            invokeBridgeInspectBatchDirect(
              compilerJars,
              makeDirectBatchJson(
                Seq(
                  makeDirectDocObj(
                    alphaIn.docReq.uri,
                    alphaSource,
                    alphaTastyPaths,
                    alphaPositions,
                  ),
                  makeDirectDocObj(
                    betaIn.docReq.uri,
                    betaSource,
                    betaTastyPaths,
                    betaPositions,
                  ),
                ),
                timeoutMs = tinyTimeoutMs,
              ),
            )
          )
          .getAsJsonObject
        val tDocs = timeoutResp.getAsJsonArray("documents")
        assertEquals(tDocs.size(), 2)
        if (tinyTimeoutMs == 0L) {
          assertEquals(
            timeoutResp.get("status").getAsString,
            "TIMEOUT",
            clues(timeoutResp.toString),
          )
          assertEquals(
            tDocs.get(0).getAsJsonObject.get("status").getAsString,
            "TIMEOUT",
          )
          assertEquals(
            tDocs.get(0).getAsJsonObject.get("reason").getAsString,
            "TASTY_INSPECTION_TIMEOUT",
          )
          assertEquals(
            tDocs.get(1).getAsJsonObject.get("status").getAsString,
            "TIMEOUT",
          )
        } else {
          // With timeoutMs = 1L, TASTYCompiler cannot finish all units in 1ms:
          // any uncompleted multi-unit doc must fail closed to TIMEOUT, never partial AVAILABLE.
          for (idx <- 0 until 2) {
            val dObj = tDocs.get(idx).getAsJsonObject
            val st = dObj.get("status").getAsString
            assert(
              st == "TIMEOUT" || st == "AVAILABLE",
              clues(dObj.toString),
            )
            if (st == "AVAILABLE") {
              val resArr = dObj.getAsJsonArray("results")
              val expectedSize =
                if (idx == 0) alphaPositions.size else betaPositions.size
              assertEquals(resArr.size(), expectedSize)
              // If AVAILABLE, every expected callsite must actually be resolved (never partial!)
              if (idx == 0) {
                assertEquals(
                  resArr.get(0).getAsJsonObject.get("status").getAsString,
                  "AVAILABLE",
                )
                assertEquals(
                  resArr.get(10).getAsJsonObject.get("status").getAsString,
                  "AVAILABLE",
                )
              }
            } else {
              assertEquals(
                dObj.get("reason").getAsString,
                "TASTY_INSPECTION_TIMEOUT",
              )
            }
          }
        }
      }
    } finally {
      provider.cancel()
    }
  }

  test("scala-3.3.9-tasty-selection-evidence") {
    runScala3VersionCheck("3.3.9")
  }

  test("scala-3.7.4-tasty-selection-evidence") {
    runScala3VersionCheck("3.7.4")
  }

  test("scala-3.9.0-tasty-selection-evidence") {
    runScala3VersionCheck("3.9.0")
  }

  test("scala-3.3.9-tasty-batch-isolation-and-position-filtering") {
    runScala3BatchAndIsolationCheck("3.3.9")
  }

  test("scala-3.7.4-tasty-batch-isolation-and-position-filtering") {
    runScala3BatchAndIsolationCheck("3.7.4")
  }

  test("scala-3.9.0-tasty-batch-isolation-and-position-filtering") {
    runScala3BatchAndIsolationCheck("3.9.0")
  }

  test("normalize-classpath-entry-for-hash-p0-1") {
    assertEquals(
      ScalaCallsiteSelectionEvidence.normalizeClasspathEntryForHash(
        "/ws/.bloop/app/bloop-bsp-clients-classes/classes-Metals-123"
      ),
      "/ws/.bloop/app/bloop-bsp-clients-classes/classes",
    )
    assertEquals(
      ScalaCallsiteSelectionEvidence.normalizeClasspathEntryForHash(
        "/ws/.bloop/app/bloop-bsp-clients-classes/classes-Codehop-import/"
      ),
      "/ws/.bloop/app/bloop-bsp-clients-classes/classes",
    )
    assertEquals(
      ScalaCallsiteSelectionEvidence.normalizeClasspathEntryForHash(
        "/ws/.bloop/app/bloop-bsp-clients-classes/test-classes-Metals-abc"
      ),
      "/ws/.bloop/app/bloop-bsp-clients-classes/test-classes",
    )
    assertEquals(
      ScalaCallsiteSelectionEvidence.normalizeClasspathEntryForHash(
        "/ws/.bloop/app/bloop-bsp-clients-classes/test-classes-Codehop-import"
      ),
      "/ws/.bloop/app/bloop-bsp-clients-classes/test-classes",
    )
    // Nested paths after the suffix are NOT rewritten
    assertEquals(
      ScalaCallsiteSelectionEvidence.normalizeClasspathEntryForHash(
        "/ws/.bloop/app/bloop-bsp-clients-classes/classes-Metals-123/sub"
      ),
      "/ws/.bloop/app/bloop-bsp-clients-classes/classes-Metals-123/sub",
    )
  }

  test("scala3-bounded-type-param-and-intersection-receivers") {
    val tmp = Files.createTempDirectory("codehop-scala3-recv-")
    val wsDir = tmp.resolve("ws")
    val srcDir = wsDir.resolve("src/main/scala/demo3")
    val outDir = tmp.resolve("out")
    Files.createDirectories(srcDir)
    val compilerJars = resolveScala3CompilerJars("3.3.9")
    val source =
      """|package demo3
         |
         |trait Base {
         |  def baseMethod(): Int = 1
         |}
         |trait Sub extends Base
         |trait Other {
         |  def otherMethod(): Int = 2
         |}
         |
         |object BoundedScala3 {
         |  def enumLookup[E <: Enumeration](e: E, s: String): e.Value = e.withName(s)
         |  def subCall[S <: Sub](s: S): Int = s.baseMethod()
         |  def interCall(x: Sub & Other): Int = x.baseMethod() + x.otherMethod()
         |}
         |""".stripMargin
    val file = srcDir.resolve("BoundedScala3.scala")
    val bytes = source.getBytes(StandardCharsets.UTF_8)
    Files.write(file, bytes)
    compileScala3(compilerJars, compilerJars :+ outDir, outDir, Seq(file))

    val md5 = ScalaCallsiteSelectionEvidence.md5Hex(bytes)
    val sha256 = ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes)
    val docIn = Scala3TastySelectionProvider.BatchDocumentInput(
      docReq = ScalaCallsiteSelectionDocumentRequest(
        uri = file.toUri.toString,
        md5 = md5,
        sourceSha256 = sha256,
        positions = List(
          posOfToken(source, "e.withName(s)", "withName"),
          posOfToken(source, "s.baseMethod()", "baseMethod"),
          posOfToken(source, "x.baseMethod()", "baseMethod"),
          posOfToken(source, "x.otherMethod()", "otherMethod"),
        ).asJava,
      ),
      docAbsPath = AbsolutePath(file),
      sourceText = source,
      verifiedMd5 = md5,
      verifiedSha256 = sha256,
    )
    val cpEntries = (Seq(outDir) ++ compilerJars).map(_.toString)
    val provider = new Scala3TastySelectionProvider(AbsolutePath(wsDir))
    try {
      val batchResults = Await.result(
        provider.inspectBatch(
          docs = Seq(docIn),
          buildTargetId = "file:/test/?id=demo3",
          scalaVersion = "3.3.9",
          platform = "jvm",
          compilerJars = compilerJars,
          classpathEntries = cpEntries,
          compilerOptions = Nil,
          outputRootPath = outDir,
          targetBaseDir = Some(wsDir),
          limits = ScalaCallsiteSelectionEvidence.effectiveLimits(null),
          cancelToken = EmptyCancelToken,
        ),
        60.seconds,
      )
      assertEquals(batchResults.size, 1)
      val doc = batchResults.head
      assertEquals(doc.status, "AVAILABLE", clues(doc.reason))

      val enumRow = doc.results.get(0).selectedCallable
      assertEquals(enumRow.memberName, "withName")
      assertEquals(enumRow.receiver.ownerSymbol, "scala/Enumeration#")
      assertEquals(enumRow.receiver.relationshipKind, "EXACT_OWNER")

      val subRow = doc.results.get(1).selectedCallable
      assertEquals(subRow.memberName, "baseMethod")
      assertEquals(subRow.receiver.ownerSymbol, "demo3/Sub#")
      assertEquals(subRow.receiver.relationshipKind, "SUBTYPE")
      assertEquals(
        subRow.receiver.supertypeChain.asScala.toList,
        List("demo3/Sub#", "demo3/Base#"),
      )

      val interBase = doc.results.get(2).selectedCallable
      assertEquals(interBase.memberName, "baseMethod")
      assertEquals(interBase.receiver.ownerSymbol, "demo3/Sub#")
      assertEquals(interBase.receiver.relationshipKind, "SUBTYPE")
      assertEquals(
        interBase.receiver.supertypeChain.asScala.toList,
        List("demo3/Sub#", "demo3/Base#"),
      )

      val interOther = doc.results.get(3).selectedCallable
      assertEquals(interOther.memberName, "otherMethod")
      assertEquals(interOther.receiver.ownerSymbol, "demo3/Other#")
      assertEquals(interOther.receiver.relationshipKind, "EXACT_OWNER")
    } finally {
      provider.cancel()
    }
  }
}
