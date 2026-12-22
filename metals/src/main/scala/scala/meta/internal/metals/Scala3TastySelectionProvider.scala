package scala.meta.internal.metals

import java.net.URI
import java.net.URL
import java.net.URLClassLoader
import java.nio.file.Files
import java.nio.file.LinkOption
import java.nio.file.Path
import java.nio.file.Paths
import java.nio.file.StandardCopyOption
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.attribute.FileTime
import java.util as ju
import java.util.concurrent.Callable
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.ExecutorService
import java.util.concurrent.Executors
import java.util.concurrent.ThreadFactory
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicInteger

import scala.collection.mutable
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.util.Try
import scala.util.control.NonFatal

import scala.meta.internal.metals.MetalsEnrichments.*
import scala.meta.io.AbsolutePath
import scala.meta.pc.CancelToken

import com.google.gson.JsonArray
import com.google.gson.JsonObject
import com.google.gson.JsonParser

/**
 * Producer B: Demand-driven callsite selection evidence for Scala 3 targets
 * via compiled `.tasty` products inspected in a bounded, isolated per-target
 * URLClassLoader running `CodehopTastyBridge`.
 */
final class Scala3TastySelectionProvider(
    workspace: AbsolutePath
) extends Cancelable {

  import Scala3TastySelectionProvider.*

  private val MaxCachedClassLoaders = 4
  private val MaxWalkedTastyFiles = 20000

  private final case class LoaderKey(scalaVersion: String, jarsHash: String)
  private final class CachedLoader(
      val loader: URLClassLoader,
      val inspectMethod: java.lang.reflect.Method,
      val inspectBatchMethod: java.lang.reflect.Method,
  ) {
    private val inFlight = new AtomicInteger(0)
    private val retired = new AtomicBoolean(false)
    private val closed = new AtomicBoolean(false)

    def tryAcquire(): Boolean =
      if (retired.get()) false
      else {
        inFlight.incrementAndGet()
        true
      }

    def release(): Unit =
      if (inFlight.decrementAndGet() == 0 && retired.get()) closeOnce()

    def retire(): Unit =
      if (retired.compareAndSet(false, true) && inFlight.get() == 0) closeOnce()

    private def closeOnce(): Unit =
      if (closed.compareAndSet(false, true)) closeQuietly(loader)
  }

  private final case class TastySourceCacheEntry(
      mtime: FileTime,
      sizeBytes: Long,
      fileKey: Option[AnyRef],
      sourcePath: Option[String],
  )

  private val loaderLock = new Object()
  private val loaderCache =
    new ju.LinkedHashMap[LoaderKey, CachedLoader](
      MaxCachedClassLoaders + 2,
      0.75f,
      true,
    ) {
      override def removeEldestEntry(
          eldest: ju.Map.Entry[LoaderKey, CachedLoader]
      ): Boolean = {
        if (size() > MaxCachedClassLoaders) {
          eldest.getValue.retire()
          true
        } else false
      }
    }

  private val threadCounter = new AtomicInteger(0)
  @volatile private var bridgeExecutor: ExecutorService = null

  private def getOrCreateExecutor(): ExecutorService = {
    val existing = bridgeExecutor
    if (existing != null && !existing.isShutdown && !existing.isTerminated) {
      existing
    } else {
      loaderLock.synchronized {
        val cur = bridgeExecutor
        if (cur != null && !cur.isShutdown && !cur.isTerminated) cur
        else {
          val created = Executors.newFixedThreadPool(
            2,
            new ThreadFactory {
              override def newThread(r: Runnable): Thread = {
                val t = new Thread(
                  r,
                  s"metals-scala3-tasty-bridge-${threadCounter.incrementAndGet()}",
                )
                t.setDaemon(true)
                t
              }
            },
          )
          bridgeExecutor = created
          created
        }
      }
    }
  }

  private val tastySourceCache =
    new ConcurrentHashMap[String, TastySourceCacheEntry]()

  @volatile private var extractedBridgeJar: Option[Path] = None

  override def cancel(): Unit = {
    loaderLock.synchronized {
      val exec = bridgeExecutor
      bridgeExecutor = null
      if (exec != null) exec.shutdownNow()
      loaderCache.values().asScala.foreach(_.retire())
      loaderCache.clear()
    }
    tastySourceCache.clear()
    extractedBridgeJar.foreach(p => Try(Files.deleteIfExists(p)))
    extractedBridgeJar = None
  }

  /**
   * Extract `/scala3-tasty-bridge.jar` strictly into an OS temp file so indexed
   * workspaces remain completely immutable.
   */
  private def resolveBridgeJar(): Either[String, Path] =
    extractedBridgeJar match {
      case Some(p) if Files.isRegularFile(p) => Right(p)
      case _ =>
        loaderLock.synchronized {
          extractedBridgeJar match {
            case Some(p) if Files.isRegularFile(p) => Right(p)
            case _ =>
              val stream =
                this.getClass.getResourceAsStream("/scala3-tasty-bridge.jar")
              if (stream == null) {
                Left("TASTY_BRIDGE_RESOURCE_MISSING")
              } else {
                var tmp: Path = null
                try {
                  tmp = Files.createTempFile(
                    "metals-scala3-tasty-bridge-",
                    ".jar",
                  )
                  tmp.toFile.deleteOnExit()
                  Files.copy(stream, tmp, StandardCopyOption.REPLACE_EXISTING)
                  extractedBridgeJar = Some(tmp)
                  Right(tmp)
                } catch {
                  case NonFatal(e) =>
                    if (tmp != null) Try(Files.deleteIfExists(tmp))
                    scribe.warn("Failed to extract scala3-tasty-bridge.jar", e)
                    Left("TASTY_BRIDGE_EXTRACT_FAILED")
                } finally {
                  Try(stream.close())
                }
              }
          }
        }
    }

  private def acquireBridge(
      scalaVersion: String,
      compilerJars: Seq[Path],
  ): Either[String, CachedLoader] = {
    val existingJars = compilerJars.filter(Files.isRegularFile(_))
    val hasCompiler = existingJars.exists(p =>
      p.getFileName.toString.startsWith("scala3-compiler")
    )
    if (!hasCompiler) return Left("SCALA3_COMPILER_JARS_UNAVAILABLE")

    resolveBridgeJar().flatMap { bridgeJar =>
      val jarsHash = ScalaCallsiteSelectionEvidence.hashStringList(
        existingJars.map(_.toAbsolutePath.normalize().toString)
      )
      val key = LoaderKey(scalaVersion, jarsHash)
      loaderLock.synchronized {
        val existing = loaderCache.get(key)
        if (existing != null && existing.tryAcquire()) {
          Right(existing)
        } else {
          var cl: URLClassLoader = null
          try {
            val urls: Array[URL] =
              (bridgeJar +: existingJars).map(_.toUri.toURL).toArray
            cl = new URLClassLoader(
              urls,
              ClassLoader.getPlatformClassLoader(),
            )
            val cls = Class.forName(
              "scala.meta.internal.metals.tastybridge.CodehopTastyBridge",
              true,
              cl,
            )
            val method = cls.getMethod("inspect", classOf[String])
            val batchMethod = cls.getMethod("inspectBatch", classOf[String])
            val cached = new CachedLoader(cl, method, batchMethod)
            cached.tryAcquire()
            loaderCache.put(key, cached)
            Right(cached)
          } catch {
            case NonFatal(e) =>
              if (cl != null) closeQuietly(cl)
              scribe.warn(
                s"Failed to load CodehopTastyBridge for Scala $scalaVersion",
                e,
              )
              Left(s"TASTY_BRIDGE_LOAD_FAILED:${e.getClass.getSimpleName}")
          }
        }
      }
    }
  }

  /**
   * Inspect a single verified Scala 3 document against its compiled `.tasty`
   * products under `outputRoot`.
   */
  def inspectDocument(
      docReq: ScalaCallsiteSelectionDocumentRequest,
      docAbsPath: AbsolutePath,
      sourceText: String,
      verifiedMd5: String,
      verifiedSha256: String,
      buildTargetId: String,
      scalaVersion: String,
      platform: String,
      compilerJars: Seq[Path],
      classpathEntries: Seq[String],
      compilerOptions: Seq[String],
      outputRootPath: Path,
      targetBaseDir: Option[Path],
      limits: ScalaCallsiteSelectionEvidence.EffectiveLimits,
      cancelToken: CancelToken,
  )(using ExecutionContext): Future[ScalaCallsiteSelectionDocumentResult] = {
    val deadlineNanos = System.nanoTime() + limits.timeoutMs.toLong * 1000000L
    cancelToken.checkCanceled()
    if (!Files.isDirectory(outputRootPath)) {
      return Future.successful(
        ScalaCallsiteSelectionEvidence.unavailableDocument(
          docReq,
          "PRODUCT_ABSENT",
          "OUTPUT_ROOT_ABSENT",
          Some(verifiedMd5),
          Some(verifiedSha256),
        )
      )
    }

    val matchingTastyEither = discoverTastyProducts(
      outputRootPath = outputRootPath,
      docAbsPath = docAbsPath.toNIO.toAbsolutePath.normalize(),
      workspaceRoot = workspace.toNIO.toAbsolutePath.normalize(),
      targetBaseDir = targetBaseDir.map(_.toAbsolutePath.normalize()),
      maxProducts = limits.maxProducts,
    )

    matchingTastyEither match {
      case Left((status, reason)) =>
        Future.successful(
          ScalaCallsiteSelectionEvidence.unavailableDocument(
            docReq,
            status,
            reason,
            Some(verifiedMd5),
            Some(verifiedSha256),
          )
        )
      case Right(Nil) =>
        Future.successful(
          ScalaCallsiteSelectionEvidence.unavailableDocument(
            docReq,
            "PRODUCT_ABSENT",
            "TASTY_PRODUCT_ABSENT",
            Some(verifiedMd5),
            Some(verifiedSha256),
          )
        )
      case Right(matchedProducts) =>
        acquireBridge(scalaVersion, compilerJars) match {
          case Left(reason) =>
            Future.successful(
              ScalaCallsiteSelectionEvidence.unavailableDocument(
                docReq,
                "UNAVAILABLE",
                reason,
                Some(verifiedMd5),
                Some(verifiedSha256),
              )
            )
          case Right(bridge) =>
            Future {
              try {
                cancelToken.checkCanceled()
                val normOutputRoot =
                  outputRootPath.toAbsolutePath
                    .normalize()
                    .toString
                    .replace('\\', '/')
                val normWorkspaceRoot =
                  workspace.toNIO.toAbsolutePath
                    .normalize()
                    .toString
                    .replace('\\', '/')
                val sortedProducts = matchedProducts.sortBy(_._1)
                val productPaths = new ju.ArrayList[String](sortedProducts.size)
                val productSha256s = new ju.LinkedHashMap[String, String]()
                val tastyAbsPaths = mutable.ListBuffer.empty[String]
                sortedProducts.foreach { case (relPath, fullPath) =>
                  productPaths.add(relPath)
                  val bytes = Files.readAllBytes(fullPath)
                  productSha256s.put(
                    relPath,
                    ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes),
                  )
                  tastyAbsPaths += fullPath.toAbsolutePath.normalize().toString
                }
                val classpathHash =
                  ScalaCallsiteSelectionEvidence.hashClasspathEntries(
                    classpathEntries
                  )
                val compilerOptionsHash =
                  ScalaCallsiteSelectionEvidence.hashCompilerOptions(
                    compilerOptions
                  )
                val compilerProduct = ScalaCallsiteSelectionCompilerProduct(
                  buildTargetId = buildTargetId,
                  compilerVersion = scalaVersion,
                  sourceSha256 = verifiedSha256,
                  outputRoot = normOutputRoot,
                  productPaths = productPaths,
                  productSha256s = productSha256s,
                  classpathHash = classpathHash,
                  compilerOptionsHash = compilerOptionsHash,
                )

                val remainingMs =
                  (deadlineNanos - System.nanoTime()) / 1000000L
                val responseJsonOpt: Either[(String, String), String] =
                  if (remainingMs <= 0L) {
                    Left(("TIMEOUT", "TASTY_INSPECTION_TIMEOUT"))
                  } else {
                    val reqObj = new JsonObject()
                    reqObj.addProperty("uri", docReq.uri)
                    reqObj.addProperty("sourceText", sourceText)
                    reqObj.addProperty("platform", platform)
                    val cpArr = new JsonArray()
                    classpathEntries.foreach(cpArr.add)
                    reqObj.add("classpath", cpArr)
                    reqObj.addProperty("outputRoot", normOutputRoot)
                    reqObj.addProperty("workspaceRoot", normWorkspaceRoot)
                    val tastyArr = new JsonArray()
                    tastyAbsPaths.foreach(tastyArr.add)
                    reqObj.add("tastyFiles", tastyArr)
                    val posArr = new JsonArray()
                    docReq.positions.asScala.foreach { p =>
                      val po = new JsonObject()
                      po.addProperty("line", p.getLine)
                      po.addProperty("character", p.getCharacter)
                      posArr.add(po)
                    }
                    reqObj.add("positions", posArr)
                    reqObj.addProperty("timeoutMs", remainingMs)

                    invokeBridge(
                      bridge = bridge,
                      method = bridge.inspectMethod,
                      payloadJson = reqObj.toString,
                      timeoutMs = remainingMs,
                      cancelToken = cancelToken,
                    )
                  }

                val workspaceClassDirs =
                  collectWorkspaceClassDirs(
                    normOutputRoot,
                    classpathEntries,
                    normWorkspaceRoot,
                  )

                responseJsonOpt match {
                  case Left((st, reason)) =>
                    ScalaCallsiteSelectionEvidence.unavailableDocument(
                      docReq,
                      st,
                      reason,
                      Some(verifiedMd5),
                      Some(verifiedSha256),
                    )
                  case Right(responseJson) =>
                    ScalaCallsiteSelectionEvidence.parseDocumentPayloadJson(
                      json = responseJson,
                      docReq = docReq,
                      verifiedMd5 = verifiedMd5,
                      verifiedSha256 = verifiedSha256,
                      compilerProduct = compilerProduct,
                      workspaceRoot = Some(normWorkspaceRoot),
                      workspaceClassDirs = workspaceClassDirs,
                      platform = platform,
                    )
                }
              } finally {
                bridge.release()
              }
            }
        }
    }
  }

  /**
   * Inspect a batch of verified Scala 3 documents against compiled `.tasty`
   * products under `outputRoot` using a single `outputRoot` directory walk and
   * a single `CodehopTastyBridge.inspectBatch` invocation.
   */
  def inspectBatch(
      docs: Seq[BatchDocumentInput],
      buildTargetId: String,
      scalaVersion: String,
      platform: String,
      compilerJars: Seq[Path],
      classpathEntries: Seq[String],
      compilerOptions: Seq[String],
      outputRootPath: Path,
      targetBaseDir: Option[Path],
      limits: ScalaCallsiteSelectionEvidence.EffectiveLimits,
      cancelToken: CancelToken,
  )(using
      ExecutionContext
  ): Future[Seq[ScalaCallsiteSelectionDocumentResult]] = {
    if (docs.isEmpty) return Future.successful(Seq.empty)
    val deadlineNanos = System.nanoTime() + limits.timeoutMs.toLong * 1000000L
    cancelToken.checkCanceled()
    if (!Files.isDirectory(outputRootPath)) {
      return Future.successful(
        docs.map { d =>
          ScalaCallsiteSelectionEvidence.unavailableDocument(
            d.docReq,
            "PRODUCT_ABSENT",
            "OUTPUT_ROOT_ABSENT",
            Some(d.verifiedMd5),
            Some(d.verifiedSha256),
          )
        }
      )
    }

    val batchDiscovery = discoverTastyProductsBatch(
      outputRootPath = outputRootPath,
      docs = docs,
      workspaceRoot = workspace.toNIO.toAbsolutePath.normalize(),
      targetBaseDir = targetBaseDir.map(_.toAbsolutePath.normalize()),
      maxProducts = limits.maxProducts,
    )

    batchDiscovery match {
      case Left((status, reason)) =>
        Future.successful(
          docs.map { d =>
            ScalaCallsiteSelectionEvidence.unavailableDocument(
              d.docReq,
              status,
              reason,
              Some(d.verifiedMd5),
              Some(d.verifiedSha256),
            )
          }
        )
      case Right(perDocMatches) =>
        val resultsArray =
          new Array[ScalaCallsiteSelectionDocumentResult](docs.size)
        val submitted =
          mutable.ArrayBuffer
            .empty[(Int, BatchDocumentInput, List[(String, Path)])]
        var i = 0
        while (i < docs.size) {
          val d = docs(i)
          perDocMatches(i) match {
            case Left((status, reason)) =>
              resultsArray(i) =
                ScalaCallsiteSelectionEvidence.unavailableDocument(
                  d.docReq,
                  status,
                  reason,
                  Some(d.verifiedMd5),
                  Some(d.verifiedSha256),
                )
            case Right(Nil) =>
              resultsArray(i) =
                ScalaCallsiteSelectionEvidence.unavailableDocument(
                  d.docReq,
                  "PRODUCT_ABSENT",
                  "TASTY_PRODUCT_ABSENT",
                  Some(d.verifiedMd5),
                  Some(d.verifiedSha256),
                )
            case Right(matchedProducts) =>
              submitted += ((i, d, matchedProducts))
          }
          i += 1
        }

        if (submitted.isEmpty) {
          Future.successful(resultsArray.toSeq)
        } else if (System.nanoTime() >= deadlineNanos) {
          submitted.foreach { case (idx, d, _) =>
            resultsArray(idx) =
              ScalaCallsiteSelectionEvidence.unavailableDocument(
                d.docReq,
                "TIMEOUT",
                "TASTY_INSPECTION_TIMEOUT",
                Some(d.verifiedMd5),
                Some(d.verifiedSha256),
              )
          }
          Future.successful(resultsArray.toSeq)
        } else {
          acquireBridge(scalaVersion, compilerJars) match {
            case Left(reason) =>
              submitted.foreach { case (idx, d, _) =>
                resultsArray(idx) =
                  ScalaCallsiteSelectionEvidence.unavailableDocument(
                    d.docReq,
                    "UNAVAILABLE",
                    reason,
                    Some(d.verifiedMd5),
                    Some(d.verifiedSha256),
                  )
              }
              Future.successful(resultsArray.toSeq)
            case Right(bridge) =>
              Future {
                try {
                  cancelToken.checkCanceled()
                  val normOutputRoot =
                    outputRootPath.toAbsolutePath
                      .normalize()
                      .toString
                      .replace('\\', '/')
                  val normWorkspaceRoot =
                    workspace.toNIO.toAbsolutePath
                      .normalize()
                      .toString
                      .replace('\\', '/')
                  val classpathHash =
                    ScalaCallsiteSelectionEvidence.hashClasspathEntries(
                      classpathEntries
                    )
                  val compilerOptionsHash =
                    ScalaCallsiteSelectionEvidence.hashCompilerOptions(
                      compilerOptions
                    )
                  val workspaceClassDirs =
                    collectWorkspaceClassDirs(
                      normOutputRoot,
                      classpathEntries,
                      normWorkspaceRoot,
                    )

                  val docsArr = new JsonArray()
                  val readySubmitted =
                    mutable.ArrayBuffer
                      .empty[
                        (
                            Int,
                            BatchDocumentInput,
                            ScalaCallsiteSelectionCompilerProduct,
                        )
                      ]

                  var j = 0
                  while (j < submitted.size) {
                    val (origIdx, docInput, matchedProducts) = submitted(j)
                    val sortedProducts = matchedProducts.sortBy(_._1)
                    val productPaths =
                      new ju.ArrayList[String](sortedProducts.size)
                    val productSha256s = new ju.LinkedHashMap[String, String]()
                    val tastyArr = new JsonArray()
                    val digestTry = Try {
                      sortedProducts.foreach { case (relPath, fullPath) =>
                        productPaths.add(relPath)
                        val bytes = Files.readAllBytes(fullPath)
                        productSha256s.put(
                          relPath,
                          ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes),
                        )
                        tastyArr.add(
                          fullPath.toAbsolutePath.normalize().toString
                        )
                      }
                    }
                    if (digestTry.isFailure) {
                      resultsArray(origIdx) =
                        ScalaCallsiteSelectionEvidence.unavailableDocument(
                          docInput.docReq,
                          "UNAVAILABLE",
                          "TASTY_PRODUCT_READ_ERROR",
                          Some(docInput.verifiedMd5),
                          Some(docInput.verifiedSha256),
                        )
                    } else {
                      val compilerProduct =
                        ScalaCallsiteSelectionCompilerProduct(
                          buildTargetId = buildTargetId,
                          compilerVersion = scalaVersion,
                          sourceSha256 = docInput.verifiedSha256,
                          outputRoot = normOutputRoot,
                          productPaths = productPaths,
                          productSha256s = productSha256s,
                          classpathHash = classpathHash,
                          compilerOptionsHash = compilerOptionsHash,
                        )
                      readySubmitted += ((origIdx, docInput, compilerProduct))
                      val docObj = new JsonObject()
                      docObj.addProperty("uri", docInput.docReq.uri)
                      docObj.addProperty("sourceText", docInput.sourceText)
                      docObj.add("tastyFiles", tastyArr)
                      val posArr = new JsonArray()
                      docInput.docReq.positions.asScala.foreach { p =>
                        val po = new JsonObject()
                        po.addProperty("line", p.getLine)
                        po.addProperty("character", p.getCharacter)
                        posArr.add(po)
                      }
                      docObj.add("positions", posArr)
                      docsArr.add(docObj)
                    }
                    j += 1
                  }

                  def failAllSubmitted(status: String, reason: String): Unit = {
                    var k = 0
                    while (k < readySubmitted.size) {
                      val (origIdx, d, _) = readySubmitted(k)
                      resultsArray(origIdx) =
                        ScalaCallsiteSelectionEvidence.unavailableDocument(
                          d.docReq,
                          status,
                          reason,
                          Some(d.verifiedMd5),
                          Some(d.verifiedSha256),
                        )
                      k += 1
                    }
                  }

                  if (readySubmitted.nonEmpty) {
                    val remainingMs =
                      (deadlineNanos - System.nanoTime()) / 1000000L
                    val responseJsonOpt: Either[(String, String), String] =
                      if (remainingMs <= 0L) {
                        Left(("TIMEOUT", "TASTY_INSPECTION_TIMEOUT"))
                      } else {
                        val batchObj = new JsonObject()
                        batchObj.addProperty("platform", platform)
                        val cpArr = new JsonArray()
                        classpathEntries.foreach(cpArr.add)
                        batchObj.add("classpath", cpArr)
                        batchObj.addProperty("outputRoot", normOutputRoot)
                        batchObj.addProperty("workspaceRoot", normWorkspaceRoot)
                        batchObj.addProperty("timeoutMs", remainingMs)
                        batchObj.add("documents", docsArr)

                        invokeBridge(
                          bridge = bridge,
                          method = bridge.inspectBatchMethod,
                          payloadJson = batchObj.toString,
                          timeoutMs = remainingMs,
                          cancelToken = cancelToken,
                        )
                      }

                    responseJsonOpt match {
                      case Left((st, reason)) =>
                        failAllSubmitted(st, reason)
                      case Right(responseJson)
                          if responseJson == null || responseJson.isEmpty =>
                        failAllSubmitted(
                          "UNAVAILABLE",
                          "EMPTY_PRODUCER_PAYLOAD",
                        )
                      case Right(responseJson) =>
                        Try(
                          JsonParser.parseString(responseJson).getAsJsonObject
                        ).toOption match {
                          case None =>
                            failAllSubmitted(
                              "UNAVAILABLE",
                              "MALFORMED_PRODUCER_PAYLOAD",
                            )
                          case Some(rootObj) =>
                            val topStatus =
                              if (
                                rootObj.has("status") && !rootObj
                                  .get("status")
                                  .isJsonNull
                              )
                                rootObj.get("status").getAsString
                              else "UNAVAILABLE"
                            val topReason =
                              if (
                                rootObj.has("reason") && !rootObj
                                  .get("reason")
                                  .isJsonNull
                              )
                                rootObj.get("reason").getAsString
                              else "TASTY_BATCH_FAILED"
                            if (topStatus != "AVAILABLE") {
                              failAllSubmitted(topStatus, topReason)
                            } else if (
                              !rootObj.has("documents") || !rootObj
                                .get("documents")
                                .isJsonArray
                            ) {
                              failAllSubmitted(
                                "UNAVAILABLE",
                                "MALFORMED_PRODUCER_PAYLOAD",
                              )
                            } else {
                              val respDocs = rootObj.getAsJsonArray("documents")
                              if (respDocs.size() != readySubmitted.size) {
                                failAllSubmitted(
                                  "UNAVAILABLE",
                                  "INCOMPLETE_BATCH_DOCUMENT_CENSUS",
                                )
                              } else {
                                var k = 0
                                while (k < readySubmitted.size) {
                                  val (origIdx, d, compilerProduct) =
                                    readySubmitted(k)
                                  val elem = respDocs.get(k)
                                  if (elem == null || !elem.isJsonObject) {
                                    resultsArray(origIdx) =
                                      ScalaCallsiteSelectionEvidence
                                        .unavailableDocument(
                                          d.docReq,
                                          "UNAVAILABLE",
                                          "MALFORMED_PRODUCER_PAYLOAD",
                                          Some(d.verifiedMd5),
                                          Some(d.verifiedSha256),
                                        )
                                  } else {
                                    val docObj = elem.getAsJsonObject
                                    val respUri =
                                      if (
                                        docObj.has("uri") && !docObj
                                          .get("uri")
                                          .isJsonNull
                                      )
                                        docObj.get("uri").getAsString
                                      else ""
                                    if (respUri != d.docReq.uri) {
                                      resultsArray(origIdx) =
                                        ScalaCallsiteSelectionEvidence
                                          .unavailableDocument(
                                            d.docReq,
                                            "UNAVAILABLE",
                                            "BATCH_DOCUMENT_URI_MISMATCH",
                                            Some(d.verifiedMd5),
                                            Some(d.verifiedSha256),
                                          )
                                    } else {
                                      resultsArray(origIdx) =
                                        ScalaCallsiteSelectionEvidence
                                          .parseDocumentPayloadJson(
                                            json = docObj.toString,
                                            docReq = d.docReq,
                                            verifiedMd5 = d.verifiedMd5,
                                            verifiedSha256 = d.verifiedSha256,
                                            compilerProduct = compilerProduct,
                                            workspaceRoot =
                                              Some(normWorkspaceRoot),
                                            workspaceClassDirs =
                                              workspaceClassDirs,
                                            platform = platform,
                                          )
                                    }
                                  }
                                  k += 1
                                }
                              }
                            }
                        }
                    }
                  }

                  resultsArray.toSeq
                } finally {
                  bridge.release()
                }
              }
          }
        }
    }
  }

  private def invokeBridge(
      bridge: CachedLoader,
      method: java.lang.reflect.Method,
      payloadJson: String,
      timeoutMs: Long,
      cancelToken: CancelToken,
  ): Either[(String, String), String] = {
    val taskFuture = getOrCreateExecutor().submit(
      new Callable[String] {
        override def call(): String = {
          val prevCl = Thread.currentThread().getContextClassLoader
          Thread.currentThread().setContextClassLoader(bridge.loader)
          try {
            method.invoke(null, payloadJson).asInstanceOf[String]
          } finally {
            Thread.currentThread().setContextClassLoader(prevCl)
          }
        }
      }
    )
    cancelToken.onCancel().thenAccept { canceled =>
      if (canceled == java.lang.Boolean.TRUE) {
        taskFuture.cancel(true)
      }
    }

    try {
      Right(taskFuture.get(timeoutMs, TimeUnit.MILLISECONDS))
    } catch {
      case _: java.util.concurrent.TimeoutException =>
        taskFuture.cancel(true)
        Left(("TIMEOUT", "TASTY_INSPECTION_TIMEOUT"))
      case _: java.util.concurrent.CancellationException =>
        taskFuture.cancel(true)
        Left(("TIMEOUT", "TASTY_INSPECTION_CANCELED"))
      case e: java.util.concurrent.ExecutionException =>
        val cause = Option(e.getCause).getOrElse(e)
        scribe.warn("CodehopTastyBridge execution failed", cause)
        Left(
          (
            "UNAVAILABLE",
            s"TASTY_BRIDGE_ERROR:${cause.getClass.getSimpleName}",
          )
        )
      case NonFatal(e) =>
        taskFuture.cancel(true)
        scribe.warn("CodehopTastyBridge invocation failed", e)
        Left(
          (
            "UNAVAILABLE",
            s"TASTY_BRIDGE_ERROR:${e.getClass.getSimpleName}",
          )
        )
    }
  }

  private def discoverTastyProducts(
      outputRootPath: Path,
      docAbsPath: Path,
      workspaceRoot: Path,
      targetBaseDir: Option[Path],
      maxProducts: Int,
  ): Either[(String, String), List[(String, Path)]] = {
    val normDoc = docAbsPath.toString.replace('\\', '/')
    val docFileName = docAbsPath.getFileName.toString
    val matched = mutable.ListBuffer.empty[(String, Path)]
    var walked = 0
    val stream = Files.walk(outputRootPath)
    var productBoundExceeded = false
    var walkBoundExceeded = false
    try {
      val iter = stream.iterator()
      while (iter.hasNext && !productBoundExceeded && !walkBoundExceeded) {
        val p = iter.next()
        val fn = p.getFileName
        if (fn != null && fn.toString.endsWith(".tasty")) {
          cachedTastySourcePath(p).foreach { sourcePathOpt =>
            walked += 1
            if (walked > MaxWalkedTastyFiles) {
              walkBoundExceeded = true
            } else {
              sourcePathOpt.foreach { recordedSource =>
                if (
                  !productBoundExceeded &&
                  matchesSourcePath(
                    recordedSource,
                    normDoc,
                    docFileName,
                    workspaceRoot,
                    targetBaseDir,
                  )
                ) {
                  val rel =
                    outputRootPath.relativize(p).toString.replace('\\', '/')
                  matched += ((rel, p))
                  if (matched.size > maxProducts) {
                    productBoundExceeded = true
                  }
                }
              }
            }
          }
        }
      }
      if (walkBoundExceeded) Left(("UNAVAILABLE", "WALK_BOUND"))
      else if (productBoundExceeded) Left(("UNAVAILABLE", "PRODUCT_BOUND"))
      else Right(matched.toList)
    } catch {
      case NonFatal(e) =>
        scribe.warn(s"Failed walking outputRoot $outputRootPath for .tasty", e)
        Left(("UNAVAILABLE", "OUTPUT_ROOT_WALK_ERROR"))
    } finally {
      stream.close()
    }
  }

  private def discoverTastyProductsBatch(
      outputRootPath: Path,
      docs: Seq[BatchDocumentInput],
      workspaceRoot: Path,
      targetBaseDir: Option[Path],
      maxProducts: Int,
  ): Either[
    (String, String),
    IndexedSeq[Either[(String, String), List[(String, Path)]]],
  ] = {
    val docCount = docs.size
    val docByNormAbs = mutable.HashMap.empty[String, mutable.ListBuffer[Int]]
    val docFileNames = mutable.HashSet.empty[String]
    val matchedByDoc =
      Array.fill(docCount)(mutable.ListBuffer.empty[(String, Path)])
    val productBoundExceeded = new Array[Boolean](docCount)

    var di = 0
    while (di < docCount) {
      val abs = docs(di).docAbsPath.toNIO.toAbsolutePath.normalize()
      val normDoc = abs.toString.replace('\\', '/')
      docByNormAbs.getOrElseUpdate(normDoc, mutable.ListBuffer.empty) += di
      val fn = abs.getFileName
      if (fn != null) docFileNames += fn.toString
      di += 1
    }

    var walked = 0
    var walkBoundExceeded = false
    val stream = Files.walk(outputRootPath)
    try {
      val iter = stream.iterator()
      while (iter.hasNext && !walkBoundExceeded) {
        val p = iter.next()
        val fn = p.getFileName
        if (fn != null && fn.toString.endsWith(".tasty")) {
          cachedTastySourcePath(p).foreach { sourcePathOpt =>
            walked += 1
            if (walked > MaxWalkedTastyFiles) {
              walkBoundExceeded = true
            } else {
              sourcePathOpt.foreach { recordedSource =>
                val normRec =
                  recordedSource.replace('\\', '/').stripPrefix("./")
                if (normRec.nonEmpty) {
                  val slash = normRec.lastIndexOf('/')
                  val recFileName =
                    if (slash >= 0) normRec.substring(slash + 1) else normRec
                  if (docFileNames.contains(recFileName)) {
                    val matchedIndices = mutable.LinkedHashSet.empty[Int]
                    docByNormAbs.get(normRec).foreach(matchedIndices ++= _)
                    if (!normRec.startsWith("/")) {
                      val wsResolved = workspaceRoot
                        .resolve(normRec)
                        .normalize()
                        .toString
                        .replace('\\', '/')
                      docByNormAbs.get(wsResolved).foreach(matchedIndices ++= _)
                      targetBaseDir.foreach { base =>
                        val baseResolved = base
                          .resolve(normRec)
                          .normalize()
                          .toString
                          .replace('\\', '/')
                        docByNormAbs
                          .get(baseResolved)
                          .foreach(matchedIndices ++= _)
                      }
                    }
                    if (matchedIndices.nonEmpty) {
                      val rel =
                        outputRootPath.relativize(p).toString.replace('\\', '/')
                      matchedIndices.foreach { docIdx =>
                        if (!productBoundExceeded(docIdx)) {
                          matchedByDoc(docIdx) += ((rel, p))
                          if (matchedByDoc(docIdx).size > maxProducts) {
                            productBoundExceeded(docIdx) = true
                          }
                        }
                      }
                    }
                  }
                }
              }
            }
          }
        }
      }
      if (walkBoundExceeded) Left(("UNAVAILABLE", "WALK_BOUND"))
      else {
        Right(
          IndexedSeq.tabulate(docCount) { idx =>
            if (productBoundExceeded(idx))
              Left(("UNAVAILABLE", "PRODUCT_BOUND"))
            else Right(matchedByDoc(idx).toList)
          }
        )
      }
    } catch {
      case NonFatal(e) =>
        scribe.warn(s"Failed walking outputRoot $outputRootPath for .tasty", e)
        Left(("UNAVAILABLE", "OUTPUT_ROOT_WALK_ERROR"))
    } finally {
      stream.close()
    }
  }

  /**
   * Look up the cached `SOURCE` path for a `.tasty` file via a single
   * `Files.readAttributes` syscall, keyed on nanosecond `FileTime`, byte size,
   * and filesystem `fileKey`. Returns `None` if `path` is not a regular file
   * (or cannot be stat'd), or `Some(sourcePathOpt)` for regular files.
   */
  private def cachedTastySourcePath(path: Path): Option[Option[String]] = {
    val key = path.toAbsolutePath.normalize().toString
    try {
      val attrs = Files.readAttributes(
        path,
        classOf[BasicFileAttributes],
        LinkOption.NOFOLLOW_LINKS,
      )
      if (!attrs.isRegularFile) return None
      val mtime = attrs.lastModifiedTime()
      val size = attrs.size()
      val fileKey = Option(attrs.fileKey())
      val existing = tastySourceCache.get(key)
      if (
        existing != null &&
        existing.mtime == mtime &&
        existing.sizeBytes == size &&
        existing.fileKey == fileKey
      ) {
        Some(existing.sourcePath)
      } else {
        val parsed = extractTastySourcePath(Files.readAllBytes(path))
        if (tastySourceCache.size() > 50000) tastySourceCache.clear()
        tastySourceCache.put(
          key,
          TastySourceCacheEntry(mtime, size, fileKey, parsed),
        )
        Some(parsed)
      }
    } catch {
      case NonFatal(_) => None
    }
  }

  private def matchesSourcePath(
      recordedSource: String,
      normDocAbs: String,
      docFileName: String,
      workspaceRoot: Path,
      targetBaseDir: Option[Path],
  ): Boolean = {
    val normRec = recordedSource.replace('\\', '/').stripPrefix("./")
    if (normRec.isEmpty) return false
    if (!normRec.endsWith(docFileName)) return false
    if (normRec == normDocAbs) return true
    if (!normRec.startsWith("/")) {
      val wsResolved =
        workspaceRoot.resolve(normRec).normalize().toString.replace('\\', '/')
      if (wsResolved == normDocAbs) return true
      if (
        targetBaseDir.exists(base =>
          base
            .resolve(normRec)
            .normalize()
            .toString
            .replace('\\', '/') == normDocAbs
        )
      ) return true
    }
    false
  }
}

object Scala3TastySelectionProvider {

  final case class BatchDocumentInput(
      docReq: ScalaCallsiteSelectionDocumentRequest,
      docAbsPath: AbsolutePath,
      sourceText: String,
      verifiedMd5: String,
      verifiedSha256: String,
  )

  def resolveJarUriOrPath(entry: String): Option[Path] =
    if (entry == null || entry.isEmpty) None
    else if (entry.startsWith("file:"))
      Try(Paths.get(URI.create(entry))).toOption
    else Try(Paths.get(entry)).toOption

  def collectWorkspaceClassDirs(
      outputRoot: String,
      classpathEntries: Seq[String],
      workspaceRoot: String,
  ): Seq[String] = {
    val normWs = workspaceRoot.replace('\\', '/').stripSuffix("/")
    val normOut = outputRoot.replace('\\', '/').stripSuffix("/")
    val cpDirs = classpathEntries
      .collect {
        case entry
            if entry != null && !entry.endsWith(".jar") && !entry.endsWith(
              ".zip"
            ) =>
          entry.replace('\\', '/').stripSuffix("/")
      }
      .filter { dir =>
        dir.nonEmpty && (
          dir == normOut ||
            (normWs.nonEmpty && (dir == normWs || dir.startsWith(
              normWs + "/"
            ))) ||
            Try(Files.isDirectory(Paths.get(dir))).getOrElse(false)
        )
      }
    (Option(normOut).filter(_.nonEmpty).toSeq ++ cpDirs).distinct
      .sortBy(-_.length)
  }

  private def closeQuietly(cl: URLClassLoader): Unit =
    try cl.close()
    catch { case NonFatal(_) => () }

  /**
   * Fast pure-JVM reader for the top-level `SOURCE` path recorded in a Scala 3
   * `.tasty` binary file's `Positions` section (works across TASTy 28.0 .. 28.9+).
   */
  def extractTastySourcePath(bytes: Array[Byte]): Option[String] = {
    if (
      bytes == null || bytes.length < 24 ||
      bytes(0) != 0x5c.toByte || bytes(1) != 0xa1.toByte ||
      bytes(2) != 0xab.toByte || bytes(3) != 0x1f.toByte
    ) return None

    var idx = 4
    def readNat(): Int = {
      var r = 0
      var b = 0
      while ({
        if (idx >= bytes.length) return -1
        b = bytes(idx) & 0xff
        idx += 1
        r = (r << 7) | (b & 0x7f)
        (b & 0x80) == 0
      }) ()
      r
    }

    def skipVarInt(): Boolean = {
      while (true) {
        if (idx >= bytes.length) return false
        val b = bytes(idx) & 0xff
        idx += 1
        if ((b & 0x80) != 0) return true
      }
      false
    }

    def readSignedInt(): Long = {
      if (idx >= bytes.length) return Long.MinValue
      var b = bytes(idx) & 0xff
      idx += 1
      var r: Long =
        if ((b & 0x40) != 0) (b & 0x7f).toLong - 128L
        else (b & 0x7f).toLong
      while ((b & 0x80) == 0) {
        if (idx >= bytes.length) return Long.MinValue
        b = bytes(idx) & 0xff
        idx += 1
        r = (r << 7) | (b & 0x7f).toLong
      }
      r
    }

    // Header: major, minor, experimental, toolingVersion, 16-byte UUID
    if (readNat() < 0 || readNat() < 0 || readNat() < 0) return None
    val toolingLen = readNat()
    if (toolingLen < 0 || idx + toolingLen + 16 > bytes.length) return None
    idx += toolingLen + 16

    // Name table
    val nameTableLen = readNat()
    if (nameTableLen < 0 || idx + nameTableLen > bytes.length) return None
    val nameTableEnd = idx + nameTableLen
    val utf8Names = mutable.ArrayBuffer.empty[Option[String]]
    while (idx < nameTableEnd) {
      val tag = bytes(idx) & 0xff
      idx += 1
      val entryLen = readNat()
      if (entryLen < 0 || idx + entryLen > nameTableEnd) return None
      if (tag == 1) {
        utf8Names += Some(
          new String(
            bytes,
            idx,
            entryLen,
            java.nio.charset.StandardCharsets.UTF_8,
          )
        )
      } else {
        utf8Names += None
      }
      idx += entryLen
    }

    def utf8At(ref: Int): Option[String] =
      if (ref >= 0 && ref < utf8Names.length) utf8Names(ref)
      else None

    // Sections
    while (idx < bytes.length) {
      val secNameRef = readNat()
      val secLen = readNat()
      if (secNameRef < 0 || secLen < 0 || idx + secLen > bytes.length)
        return None
      val secStart = idx
      val secEnd = idx + secLen
      if (utf8At(secNameRef).contains("Positions")) {
        val lines = readNat()
        if (lines < 0) return None
        var l = 0
        while (l < lines) {
          if (!skipVarInt()) return None
          l += 1
        }
        while (idx < secEnd) {
          val header = readSignedInt()
          if (header == Long.MinValue) return None
          if (header == 4L) { // TastyFormat.SOURCE
            val pathRef = readNat()
            val found = utf8At(pathRef)
            if (found.exists(_.nonEmpty)) return found
          } else {
            val hasStart = (header & 4L) != 0L
            val hasEnd = (header & 2L) != 0L
            val hasPoint = (header & 1L) != 0L
            if (hasStart && !skipVarInt()) return None
            if (hasEnd && !skipVarInt()) return None
            if (hasPoint && !skipVarInt()) return None
          }
        }
        return None
      }
      idx = secStart + secLen
    }
    None
  }
}
