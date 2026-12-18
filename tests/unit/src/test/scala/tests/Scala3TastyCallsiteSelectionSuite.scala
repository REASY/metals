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
        reporter.getClass.getMethod("hasErrors").invoke(reporter).asInstanceOf[Boolean]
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
      posOfToken(useSource, "ch.map(java.nio.channels.FileChannel.MapMode.READ_ONLY", "map"),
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
      val cpEntries = (Seq(outDir, upstreamOutDir, depJar) ++ compilerJars).map(_.toString)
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

  test("scala-3.3.9-tasty-selection-evidence") {
    runScala3VersionCheck("3.3.9")
  }

  test("scala-3.7.4-tasty-selection-evidence") {
    runScala3VersionCheck("3.7.4")
  }

  test("scala-3.9.0-tasty-selection-evidence") {
    runScala3VersionCheck("3.9.0")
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
}
