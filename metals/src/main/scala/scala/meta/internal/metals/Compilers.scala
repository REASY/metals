package scala.meta.internal.metals

import java.nio.file.Path
import java.nio.file.Paths
import java.time.Duration
import java.util as ju
import java.util.concurrent.ScheduledExecutorService
import java.util.concurrent.ScheduledFuture
import java.util.concurrent.TimeUnit

import scala.annotation.unused
import scala.collection.concurrent.TrieMap
import scala.concurrent.ExecutionContextExecutorService
import scala.concurrent.Future
import scala.concurrent.Promise
import scala.concurrent.duration.DurationInt
import scala.concurrent.duration.FiniteDuration
import scala.meta as m
import scala.util.Failure
import scala.util.Success
import scala.util.Try
import scala.util.control.NonFatal

import scala.meta.infra.Event
import scala.meta.infra.FeatureFlagProvider
import scala.meta.infra.MonitoringClient
import scala.meta.inputs.Input
import scala.meta.inputs.Position
import scala.meta.internal
import scala.meta.internal.async.CompletableCancelToken
import scala.meta.internal.metals.Compilers.PresentationCompilerKey
import scala.meta.internal.metals.MetalsEnrichments.*
import scala.meta.internal.metals.PcRestartReason.DidCompile
import scala.meta.internal.metals.PcRestartReason.InverseDependency
import scala.meta.internal.metals.decompile.DecompileBytecode
import scala.meta.internal.metals.mbt.MbtBuild
import scala.meta.internal.metals.mbt.MbtWorkspaceSymbolProvider
import scala.meta.internal.metals.mbt.ProtoGeneratedJavaFiles
import scala.meta.internal.mtags.Mtags
import scala.meta.internal.parsing.Trees
import scala.meta.internal.pc.CompletionItemData
import scala.meta.internal.pc.LogMessages
import scala.meta.internal.pc.PcSymbolInformation
import scala.meta.internal.protopc.ProtoPresentationCompiler
import scala.meta.internal.semanticdb as s
import scala.meta.internal.semanticdb.Scala.*
import scala.meta.internal.worksheets.WorksheetPcData
import scala.meta.internal.worksheets.WorksheetProvider
import scala.meta.io.AbsolutePath
import scala.meta.pc.AutoImportsResult
import scala.meta.pc.CancelToken
import scala.meta.pc.CodeActionId
import scala.meta.pc.CompletionItemPriority
import scala.meta.pc.HoverSignature
import scala.meta.pc.JavaFileManagerFactory
import scala.meta.pc.OffsetParams
import scala.meta.pc.PresentationCompiler
import scala.meta.pc.ProgressBars
import scala.meta.pc.SemanticdbFileManager
import scala.meta.pc.SymbolSearch
import scala.meta.pc.SyntheticDecorationsParams
import scala.meta.pc.VirtualFileParams

import ch.epfl.scala.bsp4j.BuildTargetIdentifier
import ch.epfl.scala.bsp4j.CompileReport
import com.google.common.cache.CacheBuilder
import com.google.common.cache.RemovalListener
import com.google.common.cache.RemovalNotification
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.CompletionItem
import org.eclipse.lsp4j.CompletionItemKind
import org.eclipse.lsp4j.CompletionList
import org.eclipse.lsp4j.CompletionParams
import org.eclipse.lsp4j.Diagnostic
import org.eclipse.lsp4j.DocumentHighlight
import org.eclipse.lsp4j.InitializeParams
import org.eclipse.lsp4j.InlayHint
import org.eclipse.lsp4j.InlayHintKind
import org.eclipse.lsp4j.InlayHintParams
import org.eclipse.lsp4j.Position as LspPosition
import org.eclipse.lsp4j.Range as LspRange
import org.eclipse.lsp4j.ReferenceParams
import org.eclipse.lsp4j.RenameParams
import org.eclipse.lsp4j.SelectionRange
import org.eclipse.lsp4j.SelectionRangeParams
import org.eclipse.lsp4j.SemanticTokens
import org.eclipse.lsp4j.SemanticTokensParams
import org.eclipse.lsp4j.SignatureHelp
import org.eclipse.lsp4j.TextDocumentIdentifier
import org.eclipse.lsp4j.TextDocumentPositionParams
import org.eclipse.lsp4j.TextEdit
import org.eclipse.lsp4j.debug as d
import org.eclipse.lsp4j.jsonrpc.messages.Either as JEither

/**
 * Manages lifecycle for presentation compilers in all build targets.
 *
 * We need a custom presentation compiler for each build target since
 * build targets can have different classpaths and compiler settings.
 */
class Compilers(
    workspace: AbsolutePath,
    config: ClientConfiguration,
    serverConfig: MetalsServerConfig,
    userConfig: () => internal.metals.config.UserConfiguration,
    buildTargets: BuildTargets,
    buffers: Buffers,
    diagnostics: Diagnostics,
    search: SymbolSearch,
    embedded: Embedded,
    workDoneProgress: WorkDoneProgress,
    sh: ScheduledExecutorService,
    time: Time,
    initializeParams: InitializeParams,
    excludedPackages: () => ExcludedPackagesHandler,
    scalaVersionSelector: ScalaVersionSelector,
    trees: Trees,
    mtags: () => Mtags,
    mtagsResolver: MtagsResolver,
    sourceMapper: SourceMapper,
    worksheetProvider: WorksheetProvider,
    completionItemPriority: () => CompletionItemPriority,
    semanticdbFileManager: SemanticdbFileManager,
    javaFileManagerFactory: JavaFileManagerFactory,
    progressBars: ProgressBars,
    timerProvider: TimerProvider,
    metrics: MonitoringClient,
    featureFlags: FeatureFlagProvider,
    mbtBuild: () => MbtBuild,
    mbtWorkspaceSymbolProvider: MbtWorkspaceSymbolProvider,
)(using ec: ExecutionContextExecutorService, rc: ReportContext)
    extends Cancelable {

  private val compiledTargets = TrieMap.empty[BuildTargetIdentifier, Boolean]

  def markTargetCompiled(id: BuildTargetIdentifier): Unit =
    compiledTargets.put(id, true)

  def invalidateCompiledTarget(id: BuildTargetIdentifier): Unit = {
    for (dep <- buildTargets.allInverseDependencies(id)) {
      compiledTargets.remove(dep)
    }
    compiledTargets.remove(id)
  }

  def isTargetCompiled(id: BuildTargetIdentifier): Boolean =
    compiledTargets.contains(id)

  def isTargetClosureCompiled(id: BuildTargetIdentifier): Boolean = {
    isTargetCompiled(id) &&
    buildTargets
      .scalaTarget(id)
      .toSeq
      .flatMap(_.info.getDependencies.asScala)
      .forall(isTargetCompiled) &&
    buildTargets
      .buildTargetTransitiveDependencies(id)
      .forall(isTargetCompiled) &&
    buildTargets
      .scalaTarget(id)
      .exists(t => java.nio.file.Files.isDirectory(t.targetroot.toNIO))
  }

  val compilerConfiguration = new CompilerConfiguration(
    workspace,
    config,
    userConfig,
    scalaVersionSelector,
    buildTargets,
    buffers,
    embedded,
    progressBars,
    sh,
    time,
    initializeParams,
    excludedPackages,
    mtagsResolver,
    sourceMapper,
    semanticdbFileManager,
    javaFileManagerFactory,
    featureFlags,
    mbtBuild,
    mtags,
    mbtWorkspaceSymbolProvider,
  )
  def fallbackClasspaths = compilerConfiguration.fallbackClasspaths

  import compilerConfiguration.*

  private val outlineFilesProvider =
    new OutlineFilesProvider(buildTargets, buffers)

  private val presentationCompilerCache = CacheBuilder
    .newBuilder()
    .maximumSize(32)
    .removalListener(
      new RemovalListener[PresentationCompilerKey, MtagsPresentationCompiler] {
        def onRemoval(
            notification: RemovalNotification[
              PresentationCompilerKey,
              MtagsPresentationCompiler,
            ]
        ): Unit = {
          notification.getValue.shutdown()
        }
      }
    )
    .build[PresentationCompilerKey, MtagsPresentationCompiler]()

  // Not a TrieMap because we want to avoid loading duplicate compilers for the same build target.
  // Not a `j.u.c.ConcurrentHashMap` because it can deadlock in `computeIfAbsent` when the absent
  // function is expensive, which is the case here.
  val jcache: ju.Map[PresentationCompilerKey, MtagsPresentationCompiler] =
    presentationCompilerCache.asMap()

  private val presentationCompilerWorksheetsCache = CacheBuilder
    .newBuilder()
    .maximumSize(32)
    .removalListener(
      new RemovalListener[AbsolutePath, MtagsPresentationCompiler] {
        def onRemoval(
            notification: RemovalNotification[
              AbsolutePath,
              MtagsPresentationCompiler,
            ]
        ): Unit = {
          notification.getValue.shutdown()
        }
      }
    )
    .build[AbsolutePath, MtagsPresentationCompiler]()

  private val jworksheetsCache
      : ju.Map[AbsolutePath, MtagsPresentationCompiler] =
    presentationCompilerWorksheetsCache.asMap()

  private val worksheetsDigests = new TrieMap[AbsolutePath, String]()

  private val cache = jcache.asScala

  private val idleCompilerTimeoutMs = 30000L

  private[metals] def evictIdleCompilers(): Unit = {
    try {
      val now = time.currentMillis()
      val toEvict = cache.collect {
        case (key, lazyPc)
            if now - lazyPc.lastAccessedMs > idleCompilerTimeoutMs =>
          (key, now - lazyPc.lastAccessedMs)
      }
      for ((key, idleMs) <- toEvict) {
        Option(jcache.remove(key)).foreach { removed =>
          scribe.debug(
            s"Shutting down idle presentation compiler for $key (idle for ${idleMs}ms)"
          )
          removed.shutdown()
        }
      }
    } catch {
      case e: Throwable =>
        scribe.error("Failed to evict idle compilers", e)
    }
  }

  @unused
  private val idleCompilerEvictionTask: ScheduledFuture[?] =
    sh.scheduleAtFixedRate(
      (() => evictIdleCompilers()): Runnable,
      10,
      10,
      TimeUnit.SECONDS,
    )

  private def buildTargetPCFromCache(
      id: BuildTargetIdentifier
  ): Option[PresentationCompiler] =
    cache.get(PresentationCompilerKey.ScalaBuildTarget(id)).collect {
      case lazyPc if lazyPc != null => lazyPc.await
    }

  private val worksheetsCache = jworksheetsCache.asScala

  private var lastPathWithFallbackCompiler: Option[AbsolutePath] = None

  // The "fallback" compiler is used for source files that don't belong to a build target.
  private def fallbackCompiler(path: AbsolutePath): PresentationCompiler = {
    val language = path.toLanguage
    jcache
      .compute(
        PresentationCompilerKey.Default(language),
        (_, value) => {
          val scalaVersion =
            scalaVersionSelector.fallbackScalaVersion()

          Option(value) match {
            case Some(lazyPc) if language.isJava =>
              // Always use the same compiler for Java because the fallback
              // Java compiler is not switching between compiler versions like
              // we do for the fallback Scala 2.12/2.13/3 Scala compilers.
              lazyPc
            case Some(standalone: StandaloneCompiler)
                if isCompilerFor(standalone, scalaVersion) =>
              standalone
            case Some(lazyPc) =>
              lazyPc.await.shutdown()
              standaloneScalaCompiler(
                scalaVersion,
                fallbackClasspaths.scalaCompilerClasspath(),
              )
            case None =>
              if (language.isJava) {
                StandaloneJavaCompiler(
                  search,
                  completionItemPriority(),
                  fallbackClasspaths.javaCompilerClasspath(),
                )
              } else {
                standaloneScalaCompiler(
                  scalaVersion,
                  fallbackClasspaths.scalaCompilerClasspath(),
                )
              }
          }
        },
      )
      .await
  }

  // A fallback compiler differentiated by a scala version, if it's known (needed to
  // get the matching classpath, since we filter it based on the scala version).
  // Used for reuse/optimisation purposes.
  private def fallbackCompilerForTarget(
      path: AbsolutePath
  ): PresentationCompiler = {
    val fallbackBinaryVersion =
      ScalaVersions.scalaBinaryVersionFromFullVersion(
        scalaVersionSelector.fallbackScalaVersion()
      )
    val targetBinaryVersion =
      if (path.isScalaFilename)
        buildTargets
          .inverseSources(path)
          .flatMap(buildTargets.scalaTarget)
          .map(_.scalaBinaryVersion)
      else None
    targetBinaryVersion match {
      case Some(binaryVersion)
          if binaryVersion != fallbackBinaryVersion &&
            ScalaVersions.isSupportedScalaBinaryVersion(binaryVersion) =>
        scalaFallbackCompiler(binaryVersion)
      case _ => fallbackCompiler(path)
    }
  }

  private def scalaFallbackCompiler(
      scalaBinaryVersion: String
  ): PresentationCompiler =
    jcache
      .compute(
        PresentationCompilerKey.ScalaFallback(scalaBinaryVersion),
        (_, value) => {
          val scalaVersion =
            scalaVersionSelector.fallbackScalaVersion(scalaBinaryVersion)
          Option(value) match {
            case Some(standalone: StandaloneCompiler)
                if isCompilerFor(standalone, scalaVersion) =>
              standalone
            case existing =>
              existing.foreach(_.await.shutdown())
              standaloneScalaCompiler(
                scalaVersion,
                fallbackClasspaths.scalaCompilerClasspath(scalaBinaryVersion),
              )
          }
        },
      )
      .await

  // We can't use `PresentationCompiler.scalaVersion()` directly due to a bug:
  // https://github.com/scala/scala3/issues/27698
  // e.g. for 3.10.1 3.10.1-bin-nonbootstrapped is reported instead.
  // The overriden StandaloneCompiler.scalaVersion works fine.
  private def isCompilerFor(
      pc: StandaloneCompiler,
      scalaVersion: String,
  ): Boolean =
    pc.scalaVersion == scalaVersion

  private def standaloneScalaCompiler(
      scalaVersion: String,
      classpath: Seq[Path],
  ): MtagsPresentationCompiler =
    StandaloneCompiler(
      scalaVersion,
      search,
      classpath,
      completionItemPriority(),
      fallbackPresentationCompilerSourcepathSupplier(scalaVersion),
      serverConfig.compilers.sourcePathMode,
    )

  private def fallbackCompilerKeys: Iterable[PresentationCompilerKey] =
    cache.keys.collect {
      case key: PresentationCompilerKey.Default => key
      case key: PresentationCompilerKey.ScalaFallback => key
    }

  def loadedPresentationCompilerCount(): Int =
    cache.values.count(_.current.exists(_.isLoaded()))

  private val scala3TastySelectionProvider =
    new Scala3TastySelectionProvider(workspace)

  override def cancel(): Unit = {
    presentationCompilerCache.invalidateAll()
    presentationCompilerWorksheetsCache.invalidateAll()
    worksheetsDigests.clear()
    outlineFilesProvider.clear()
    scala3TastySelectionProvider.cancel()
  }

  def restartAll(): Unit = {
    val count = cache.size
    cancel()
    scribe.debug(
      s"restarted ${count} presentation compiler${LogMessages.plural(count)}"
    )
  }

  def load(paths: Seq[AbsolutePath]): Future[Unit] =
    if (Testing.isEnabled) Future.successful(())
    else {
      Future {
        val targets = paths
          .filter(_.isScalaFilename)
          .flatMap(path => buildTargets.inverseSources(path).toList)
          .distinct
        targets.foreach { target =>
          loadCompiler(target).foreach { pc =>
            pc
              .hover(
                CompilerOffsetParams(
                  Paths.get("Main.scala").toUri(),
                  "object Ma\n",
                  "object Ma".length(),
                )
              )
              .thenApply(_.map(_.toLsp()))
          }
        }
      }
    }

  def didClose(path: AbsolutePath): Unit = {
    inFlightDidChange.remove(path).foreach(_.token.cancel())
    // Loading a compiler here can undo idle eviction. Even a cached compiler
    // can start a fresh compiler session on didClose if it isn't loaded.
    if (path.isScalaFilename || path.isJavaFilename) {
      cachedCompiler(path)
        .flatMap(_.current)
        .filter(_.isLoaded())
        .foreach(_.didClose(path.toNIO.toUri()))
    }
  }

  private def cachedCompiler(
      path: AbsolutePath
  ): Option[MtagsPresentationCompiler] = {
    worksheetsCache.get(path).orElse {
      val target = buildTargets.inverseSources(path).orElse {
        // Resolve the owner without regenerating a deleted Java outline.
        if (path.isJavaFilename)
          ProtoGeneratedJavaFiles
            .protoPathFor(workspace, path)
            .flatMap(buildTargets.inverseSources)
        else None
      }
      target
        .flatMap { id =>
          val key =
            if (path.isJavaFilename) PresentationCompilerKey.JavaBuildTarget(id)
            else PresentationCompilerKey.ScalaBuildTarget(id)
          cache.get(key)
        }
        .orElse(cache.get(PresentationCompilerKey.Default(path.toLanguage)))
    }
  }

  def didFocus(path: AbsolutePath): Future[Option[List[Diagnostic]]] = {
    val maybeDiagnostics =
      for (pc <- loadCompiler(path))
        yield {
          val request = startDiagnosticsRequest(path)
          val token = request.token
          completeWhenDone(request) {
            timerProvider
              .withTimer(
                s"[${pc.buildTargetId()}] computed diagnostics",
                reportStatus = false,
                onlyIf = serverConfig.statistics.isDiagnostics,
              ) {
                didChangePc(
                  path,
                  shouldReturnDiagnostics =
                    userConfig().presentationCompilerDiagnostics,
                  token,
                )
              }
              .transformWith {
                case Success((timer, result)) =>
                  metrics.recordEvent(
                    Event
                      .duration("diagnostics", timer.elapsed)
                      .withLanguage(path.toJLanguage)
                  )
                  if (token.isCancelled) awaitNewerDiagnostics(path, request)
                  else {
                    diagnostics.publishDiagnosticsNotAdjusted(path, result)
                    Future.successful(Some(result))
                  }
                case Failure(_) if token.isCancelled =>
                  awaitNewerDiagnostics(path, request)
                case Failure(error) =>
                  Future.failed(error)
              }
          }
        }

    maybeDiagnostics.getOrElse {
      diagnostics.publishDiagnosticsNotAdjusted(path, Nil)
      Future.successful(Some(Nil))
    }
  }

  /**
   * A diagnostics request for a single file.
   *
   * @param token cancelled when a newer request for the same file starts
   * @param done completed once this request either published its diagnostics
   *             or was cancelled
   */
  private case class DiagnosticsRequest(
      token: CompletableCancelToken,
      done: Promise[Unit],
  )

  private val inFlightDidChange =
    TrieMap.empty[AbsolutePath, DiagnosticsRequest]

  private def startDiagnosticsRequest(
      path: AbsolutePath
  ): DiagnosticsRequest = {
    val request =
      DiagnosticsRequest(new CompletableCancelToken(), Promise[Unit]())
    inFlightDidChange.put(path, request).foreach(_.token.cancel())
    request
  }

  /**
   * Completes `request.done` once `body` finishes, whatever the outcome, also
   * when `body` throws before returning a future. Otherwise an older request
   * waiting in [[awaitNewerDiagnostics]] would never complete.
   *
   * `done` is completed successfully even on failure: waiters only need to
   * know that the request finished, and they check its token to see whether
   * an even newer request replaced it.
   */
  private def completeWhenDone[T](
      request: DiagnosticsRequest
  )(body: => Future[T]): Future[T] = {
    val result =
      try body
      catch { case NonFatal(error) => Future.failed(error) }
    result.andThen { case _ => request.done.trySuccess(()) }
  }

  /**
   * A cancelled `didFocus` request returns only once the request that replaced
   * it is done, so that the diagnostics for the file are published by the time
   * the returned future completes. For example, a compilation finishing right
   * after `didFocus` triggers another `didFocus` for the focused document,
   * which would otherwise make the first one return before anything is
   * published.
   */
  private def awaitNewerDiagnostics(
      path: AbsolutePath,
      cancelled: DiagnosticsRequest,
  ): Future[Option[List[Diagnostic]]] =
    inFlightDidChange.get(path) match {
      case Some(newer) if newer ne cancelled =>
        newer.done.future.flatMap { _ =>
          // the newer request might have been cancelled as well
          if (newer.token.isCancelled) awaitNewerDiagnostics(path, newer)
          else Future.successful(None)
        }
      case _ => Future.successful(None)
    }

  private val diagnosticsDebouncerDelay: FiniteDuration =
    if (Testing.isEnabled) 0.millis
    else sys.Prop[Int]("metals.errors-delay").option.getOrElse(500).millis
  private val fileDidChange: BatchedFunction[AbsolutePath, Unit] =
    BatchedFunction.fromFuture[AbsolutePath, Unit](
      changedFiles => {
        for {
          _ <- sh.sleep(diagnosticsDebouncerDelay)
          futures =
            for {
              file <- changedFiles.distinct
            } yield {
              val request = startDiagnosticsRequest(file)
              val token = request.token
              completeWhenDone(request) {
                timerProvider
                  .withTimer(
                    "computed diagnostics",
                    reportStatus = false,
                    onlyIf = false,
                  ) {
                    didChangePc(file, token = token)
                  }
                  .transformWith {
                    case Success((timer, reportedDiagnostics)) =>
                      metrics.recordEvent(
                        Event
                          .duration("diagnostics", timer.elapsed)
                          .withLanguage(file.toJLanguage)
                      )
                      if (!token.isCancelled) {
                        diagnostics.publishDiagnosticsNotAdjusted(
                          file,
                          reportedDiagnostics,
                        )
                      }
                      Future.unit
                    case Failure(_) if token.isCancelled =>
                      Future.unit
                    case Failure(error) =>
                      Future.failed(error)
                  }
              }
            }
          _ <- Future.sequence(futures)
        } yield ()
      },
      "fileDidChange",
    )

  /**
   * Compile a file with the -explain flag to get detailed error explanations.
   * This creates a temporary presentation compiler with the -explain option.
   */
  def compileWithExplain(path: AbsolutePath): Future[List[Diagnostic]] = {
    buildTargets.inverseSources(path) match {
      case Some(targetId) =>
        buildTargets.scalaTarget(targetId) match {
          case Some(scalaTarget)
              if ScalaVersions.isScala3Version(scalaTarget.scalaVersion) =>
            compileWithExplainForTarget(path, scalaTarget)
          case Some(_) =>
            // -explain is only available for Scala 3
            Future.successful(Nil)
          case None =>
            Future.successful(Nil)
        }
      case None =>
        Future.successful(Nil)
    }
  }

  private def compileWithExplainForTarget(
      path: AbsolutePath,
      scalaTarget: ScalaTarget,
  ): Future[List[Diagnostic]] = {
    val scalaVersion = scalaTarget.scalaVersion
    mtagsResolver.resolve(scalaVersion) match {
      case Some(mtags) =>
        val explainCompiler = ScalaLazyCompiler(
          scalaTarget,
          mtags,
          search,
          completionItemPriority(),
          serverConfig.compilers.sourcePathMode,
          additionalOptions = Seq("-explain"),
        )

        val (input, _, adjust) =
          sourceMapper.pcMapping(path, scalaVersion)
        val params = CompilerVirtualFileParams(
          path.toNIO.toUri(),
          input.value,
          EmptyCancelToken,
          outlineFilesProvider.getOutlineFiles(
            Some(explainCompiler.buildTargetId)
          ),
          shouldReturnDiagnostics = true,
        )
        explainCompiler.await
          .didChange(params)
          .asScala
          .map(_.asScala.map(adjust.adjustDiagnostic).toList)
          .andThen { case _ =>
            // Clean up the temporary compiler
            explainCompiler.shutdown()
          }

      case None =>
        Future.successful(Nil)
    }
  }

  private def checkBufferDifferenceAndInvalidate(path: AbsolutePath): Unit = {
    val differs =
      buffers.get(path).exists(buf => !path.readTextOpt.contains(buf))
    if (differs) {
      for (targetId <- buildTargets.inverseSources(path)) {
        invalidateCompiledTarget(targetId)
      }
    }
  }

  private def didChangePc(
      path: AbsolutePath,
      shouldReturnDiagnostics: Boolean = false,
      token: CancelToken = EmptyCancelToken,
  ): Future[List[Diagnostic]] = {
    checkBufferDifferenceAndInvalidate(path)
    loadCompiler(path)
      .map { pc =>
        val (input, _, adjust) =
          sourceMapper.pcMapping(path, pc.scalaVersion())

        outlineFilesProvider.didChange(pc.buildTargetId(), path)

        for {
          ds <-
            pc
              .didChange(
                CompilerVirtualFileParams(
                  path.toNIO.toUri,
                  input.value,
                  token,
                  outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
                  shouldReturnDiagnostics =
                    shouldReturnDiagnostics || userConfig().presentationCompilerDiagnostics,
                )
              )
              .asScala
        } yield {
          ds.asScala.map(adjust.adjustDiagnostic).toList

        }
      }
      .getOrElse(Future.successful(Nil))
  }

  def didChange(path: AbsolutePath): Future[Unit] = {
    checkBufferDifferenceAndInvalidate(path)
    if (userConfig().presentationCompilerDiagnostics)
      // Batch/debounce these requests since they can arrive in bursts
      fileDidChange(Seq(path))
    else
      didChangePc(path, shouldReturnDiagnostics = false).ignoreValue
  }

  def didChangeWithDiagnostics(
      path: AbsolutePath
  ): Future[List[Diagnostic]] = {
    didChangePc(path, shouldReturnDiagnostics = true)
  }

  def didCompile(report: CompileReport): Unit = {
    if (report.getErrors > 0) {
      invalidateCompiledTarget(report.getTarget)
    }
    val isSuccessful = report.getErrors == 0
    val isBestEffortCompilation =
      buildTargets
        .scalaTarget(report.getTarget)
        .map(_.isBestEffort)
        .getOrElse(false)
    buildTargetPCFromCache(report.getTarget).foreach { pc =>
      if (
        outlineFilesProvider.shouldRestartPc(
          report.getTarget,
          DidCompile(isSuccessful),
        )
      ) {
        pc.restart()
        loadCompiler(report.getTarget)
      }
    }

    outlineFilesProvider.onDidCompile(report.getTarget(), isSuccessful)

    if (isSuccessful || isBestEffortCompilation) {
      // Restart PC for all build targets that depend on this target since the classfiles
      // may have changed.
      for {
        target <- buildTargets.allInverseDependencies(report.getTarget)
        if target != report.getTarget
        if outlineFilesProvider.shouldRestartPc(target, InverseDependency)
        compiler <- buildTargetPCFromCache(target)
      } {
        compiler.restart()
      }
    }
  }

  def clearFallbackCompilerCache(): Unit = {
    for {
      key <- fallbackCompilerKeys.toList
      pc <- Option(jcache.remove(key))
    } {
      pc.await.shutdown()
    }
  }

  def restartFallbackCompilers(): Unit = {
    for {
      key <- fallbackCompilerKeys.toList
      compiler <- Option(jcache.get(key))
    } {
      compiler.await.restart()
    }
  }

  /**
   * Restart all Java presentation compilers (both build-target-specific and fallback).
   * This is needed when proto files change because the Java compiler caches resolved symbols
   * and won't re-request them from the file manager until restarted.
   */
  def restartJavaCompilers(): Unit = {
    for {
      (key, lazyPc) <- cache
      if key.isInstanceOf[PresentationCompilerKey.JavaBuildTarget] ||
        (key.isInstanceOf[PresentationCompilerKey.Default] &&
          key.asInstanceOf[PresentationCompilerKey.Default].language.isJava)
    } {
      scribe.debug(s"Restarting Java compiler for $key")
      lazyPc.await.restart()
    }
  }

  /**
   * Restart the PC for this target and all build targets that depend on it.
   *
   * This is necessary when the user makes code changes and downstream targets may
   * have loaded symbols from that target (either from sources or its classpath). In order to see
   * these changes the PC needs to be restarted.
   */
  def restartPresentationCompilers(target: BuildTargetIdentifier): Unit = {
    // Restart PC for all build targets that depend on this target
    for {
      target <- buildTargets.allInverseDependencies(target)
      key <- List(
        PresentationCompilerKey.ScalaBuildTarget(target),
        PresentationCompilerKey.JavaBuildTarget(target),
      )
      compiler <- cache.get(key).map(_.await)
    } {
      scribe.debug(s"Restarting PC for target ${target.getUri}")
      compiler.restart()
    }
  }

  def completionItemResolve(
      item: CompletionItem
  ): Future[CompletionItem] = {
    for {
      data <- item.data
      target = new BuildTargetIdentifier(data.target)
      compiler <-
        if (data.kind == CompletionItemData.JavaKind) {
          // files without a build target are served by the default Java compiler
          val key =
            if (data.target == CompilerConfiguration.StandaloneJavaTarget)
              PresentationCompilerKey.Default(s.Language.JAVA)
            else PresentationCompilerKey.JavaBuildTarget(target)
          cache.get(key).collect {
            case lazyPc if lazyPc != null => lazyPc.await
          }
        } else buildTargetPCFromCache(target)
    } yield compiler.completionItemResolve(item, data.symbol).asScala
  }.getOrElse(Future.successful(item))

  /**
   * Calculates completions for a expression evaluator at breakpointPosition
   *
   * @param path path to file containing ht ebreakpoint
   * @param breakpointPosition actual breakpoint position
   * @param token cancel token for the compiler
   * @param expression expression that is currently being types
   * @param isZeroBased whether the client supports starting at 0 or 1 index
   * @return
   */
  def debugCompletions(
      path: AbsolutePath,
      breakpointPosition: LspPosition,
      token: CancelToken,
      expression: d.CompletionsArguments,
      isZeroBased: Boolean,
  ): Future[Seq[d.CompletionItem]] = {

    /**
     * Find the offset of the cursor inside the modified expression.
     * We need it to give the compiler the right offset.
     *
     * @param modified modified expression with indentation inserted
     * @param indentation indentation of the current breakpoint
     * @return offset where the compiler should insert completions
     */
    def expressionOffset(modified: String, indentation: String) = {
      val line = expression.getLine()
      val column = expression.getColumn()
      modified.split("\n").zipWithIndex.take(line).foldLeft(0) {
        case (offset, (lineText, index)) =>
          if (index + 1 == line) {
            if (line > 1)
              offset + column + indentation.size - 1
            else
              offset + column - 1
          } else offset + lineText.size + 1
      }
    }
    loadCompiler(path)
      .map { compiler =>
        val input = path.toInputFromBuffers(buffers)
        breakpointPosition.toMeta(input) match {
          case Some(metaPos) =>
            val oldText = metaPos.input.text
            val lineStart = oldText.indexWhere(
              c => c != ' ' && c != '\t',
              metaPos.start + 1,
            )

            val indentationSize = lineStart - metaPos.start
            val indentationChar =
              if (oldText.lift(lineStart - 1).exists(_ == '\t')) '\t' else ' '
            val indentation = indentationChar.toString * indentationSize

            val expressionText =
              expression.getText().replace("\n", s"\n$indentation")

            val prev = oldText.substring(0, lineStart)
            val succ = oldText.substring(lineStart)
            // insert expression at the start of breakpoint's line and move the lines one down
            val modified = s"$prev;$expressionText\n$indentation$succ"

            val rangeEnd =
              lineStart + expressionOffset(expressionText, indentation) + 1

            /**
             * Calculate the start if insertText is used for item, which does not declare an exact start.
             */
            def insertStart = {
              var i = rangeEnd - 1
              while (modified.charAt(i).isLetterOrDigit) i -= 1
              if (isZeroBased) i else i + 1
            }

            val offsetParams =
              CompilerOffsetParams(
                path.toURI,
                modified,
                rangeEnd,
                token,
                outlineFilesProvider.getOutlineFiles(compiler.buildTargetId()),
              )

            val previousLines = expression
              .getText()
              .split("\n")

            // we need to adjust start to point at the start of the replacement in the expression
            val adjustStart =
              /* For multiple line we need to insert at the correct offset and
               * then adjust column by indentation that was added to the expression
               */
              if (previousLines.size > 1)
                previousLines
                  .take(expression.getLine() - 1)
                  .map(_.size + 1)
                  .sum - indentationSize
              // for one line we only need to adjust column with indentation + ; that was added to the expression
              else -(1 + indentationSize)

            compiler
              .complete(offsetParams)
              .asScala
              .map(list =>
                list.getItems.asScala.toSeq
                  .map(
                    toDebugCompletionItem(
                      _,
                      adjustStart,
                      Position.Range(
                        input.copy(value = modified),
                        insertStart,
                        rangeEnd,
                      ),
                    )
                  )
              )
          case None =>
            scribe.debug(s"$breakpointPosition was not found in $path ")
            Future.successful(Nil)
        }
      }
      .getOrElse(Future.successful(Nil))
  }

  def semanticTokens(
      params: SemanticTokensParams,
      token: CancelToken,
  ): Future[SemanticTokens] = {
    val path = params.getTextDocument.getUri.toAbsolutePath
    val emptyTokens = ju.Collections.emptyList[Integer]();
    if (path.isTwirlTemplate) {
      Future { new SemanticTokens(emptyTokens) }
    } else {
      loadCompiler(path)
        .map { compiler =>
          val (input, _, adjust) =
            sourceAdjustments(
              params.getTextDocument().getUri(),
              compiler.scalaVersion(),
            )

          val vFile =
            CompilerVirtualFileParams(
              path.toNIO.toUri(),
              input.text,
              token,
              outlineFilesProvider.getOutlineFiles(compiler.buildTargetId()),
            )
          val isScala3 = ScalaVersions.isScala3Version(compiler.scalaVersion())

          compiler
            .semanticTokens(vFile)
            .asScala
            .map { nodes =>
              val plist =
                try {
                  SemanticTokensProvider.provide(
                    nodes.asScala.toList,
                    vFile,
                    path,
                    isScala3,
                    trees,
                  )
                } catch {
                  case NonFatal(e) =>
                    scribe.error(
                      s"Failed to tokenize input for semantic tokens for $path",
                      e,
                    )
                    Nil
                }

              val tokens =
                SemanticTokensProvider.findCorrectStart(
                  0,
                  0,
                  plist.toList,
                  adjust,
                )
              if (isScala3 && path.isWorksheet) {
                new SemanticTokens(
                  SemanticTokensProvider.adjustForScala3Worksheet(tokens).asJava
                )
              } else {
                new SemanticTokens(tokens.asJava)
              }
            }
        }
        .getOrElse(Future.successful(new SemanticTokens(emptyTokens)))
    }

  }

  def inlayHints(
      params: InlayHintParams,
      token: CancelToken,
  ): Future[ju.List[InlayHint]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      def inlayHintsFallback(
          params: SyntheticDecorationsParams
      ): Future[ju.List[InlayHint]] = {
        pc.syntheticDecorations(params)
          .asScala
          .map(
            _.map { d =>
              val hint = new InlayHint()
              hint.setPosition(d.range().getStart())
              hint.setLabel(d.label())
              val kind =
                if (d.kind() <= 2) InlayHintKind.Type
                else InlayHintKind.Parameter
              hint.setKind(kind)
              hint.setData(
                internal.pc.InlayHints
                  .toData(params.uri().toString(), List(Left("")))
              )
              hint
            }
          )
      }

      def adjustInlayHints(
          inlayHints: ju.List[InlayHint]
      ): ju.List[InlayHint] = {
        inlayHints.asScala
          .dropWhile { hint =>
            val adjusted =
              adjust.adjustPosition(hint.getPosition())
            adjusted.getLine() < 0 || adjusted.getCharacter() < 0
          }
          .map { hint =>
            hint.setPosition(
              adjust.adjustPosition(hint.getPosition(), adjustToZero = false)
            )
            InlayHintCompat.maybeFixInlayHintData(
              hint,
              params.getTextDocument().getUri(),
            )
          }
          .asJava
      }

      val rangeParams =
        CompilerRangeParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
      val options = userConfig().inlayHints
      val pcParams = CompilerInlayHintsParams(
        rangeParams,
        inferredTypes = options.inferredType,
        implicitParameters = options.implicitArguments,
        implicitConversions = options.implicitConversions,
        typeParameters = options.typeParameters,
        byNameParameters = options.byNameParameters,
        hintsInPatternMatch = options.hintsInPatternMatch,
        hintsXRayMode = options.hintsXRayMode,
        namedParameters = options.namedParameters,
        closingLabels = options.closingLabels,
      )

      pc
        .inlayHints(pcParams)
        .asScala
        .flatMap { hints =>
          if (hints.isEmpty) {
            inlayHintsFallback(pcParams.toSyntheticDecorationsParams)
              .map(adjustInlayHints)
          } else {
            Future.successful(adjustInlayHints(hints))
          }
        }
    }
      .getOrElse(Future.successful(Nil.asJava))
  }

  def completions(
      params: CompletionParams,
      token: CancelToken,
  ): Future[CompletionList] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val outlineFiles =
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
      val offsetParams =
        CompilerOffsetParamsUtils.fromPos(pos, token, outlineFiles)
      pc.complete(offsetParams)
        .asScala
        .map { list =>
          adjust.adjustCompletionListInPlace(list)
          list
        }
    }.getOrElse(Future.successful(new CompletionList(Nil.asJava)))

  def completions(
      id: BuildTargetIdentifier,
      offsetParams: CompilerOffsetParams,
  ): Future[CompletionList] = {
    loadCompiler(id)
      .map { pc =>
        pc.complete(offsetParams).asScala
      }
      .getOrElse(Future.successful(new CompletionList(Nil.asJava)))
  }

  def autoImports(
      params: TextDocumentPositionParams,
      name: String,
      findExtensionMethods: Boolean,
      token: CancelToken,
  ): Future[ju.List[AutoImportsResult]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.autoImports(
        name,
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        ),
        findExtensionMethods,
      ).asScala
        .map { list =>
          list.map(adjust.adjustImportResult)
          list
        }
    }
  }.getOrElse(Future.successful(Nil.asJava))

  def insertInferredType(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[ju.List[TextEdit]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val offset =
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.InsertInferredType)
        )
          pc.codeAction(
            offset,
            CodeActionId.InsertInferredType,
            ju.Optional.empty(),
          )
        else
          pc.insertInferredType(offset)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
  }.getOrElse(Future.successful(Nil.asJava))

  def inlineEdits(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[ju.List[TextEdit]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val offsetParams = CompilerOffsetParamsUtils.fromPos(
        pos,
        token,
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
      )
      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.InlineValue)
        )
          pc.codeAction(
            offsetParams,
            CodeActionId.InlineValue,
            ju.Optional.empty(),
          )
        else
          pc.inlineValue(offsetParams)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }.getOrElse(Future.successful(Nil.asJava))

  def inlineValues(
      params: l.InlineValueParams,
      token: CancelToken,
  ): Future[ju.List[l.InlineValue]] = {
    val path = params.getTextDocument.getUri.toAbsolutePath
    loadCompiler(path)
      .flatMap { compiler =>
        val (input, adjustRequest, adjustResponse) =
          sourceAdjustments(
            params.getTextDocument.getUri,
            compiler.scalaVersion(),
          )
        val range = params.getRange
        val adjustedRange =
          new LspRange(
            adjustRequest(range.getStart),
            adjustRequest(range.getEnd),
          )
        val adjustedStopped =
          Option(params.getContext)
            .flatMap(context => Option(context.getStoppedLocation))
            .map(range =>
              new LspRange(
                adjustRequest(range.getStart),
                adjustRequest(range.getEnd),
              )
            )
            .getOrElse(adjustedRange)
        for {
          metaRange <- adjustedRange.toMeta(input)
          metaStopped <- adjustedStopped.toMeta(input)
        } yield {
          val rangeParams = CompilerRangeParamsUtils.fromPos(
            metaRange,
            token,
            outlineFilesProvider.getOutlineFiles(compiler.buildTargetId()),
          )
          compiler
            .inlineValues(rangeParams, metaStopped.end)
            .asScala
            .map { values =>
              adjustInlineValues(values, adjustResponse)
              values
            }
        }
      }
      .getOrElse(Future.successful(Nil.asJava))
  }

  private def adjustInlineValues(
      values: ju.List[l.InlineValue],
      adjust: AdjustLspData,
  ): Unit =
    values.forEach { value =>
      value.get() match {
        case text: l.InlineValueText =>
          adjustInlineValueText(text, adjust)
        case lookup: l.InlineValueVariableLookup =>
          adjustInlineValueVariableLookup(lookup, adjust)
        case expression: l.InlineValueEvaluatableExpression =>
          adjustInlineValueEvaluatableExpression(expression, adjust)
        case _ =>
      }
    }

  private def adjustInlineValueText(
      text: l.InlineValueText,
      adjust: AdjustLspData,
  ): Unit =
    text.setRange(adjust.adjustRange(text.getRange()))

  private def adjustInlineValueVariableLookup(
      lookup: l.InlineValueVariableLookup,
      adjust: AdjustLspData,
  ): Unit =
    lookup.setRange(adjust.adjustRange(lookup.getRange()))

  private def adjustInlineValueEvaluatableExpression(
      expression: l.InlineValueEvaluatableExpression,
      adjust: AdjustLspData,
  ): Unit =
    expression.setRange(adjust.adjustRange(expression.getRange()))

  def documentHighlight(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[ju.List[DocumentHighlight]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.documentHighlight(
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
      ).asScala
        .map { highlights =>
          adjust.adjustDocumentHighlight(highlights)
        }
    }
  }.getOrElse(Future.successful(Nil.asJava))

  def references(
      params: ReferenceParams,
      token: CancelToken,
      additionalAdjust: AdjustRange,
  ): Future[List[ReferencesResult]] = {
    withPCAndAdjustLsp(params) { case (pc, pos, adjust) =>
      val requestParams = new internal.pc.PcReferencesRequest(
        CompilerOffsetParamsUtils.fromPos(pos, token),
        params.getContext().isIncludeDeclaration(),
        JEither.forLeft(pos.start),
      )
      pc.references(requestParams)
        .asScala
        .map(
          _.asScala
            .map(
              adjust.adjustReferencesResult(
                _,
                additionalAdjust,
                requestParams.file.text(),
              )
            )
            .toList
        )
    }
  }.getOrElse(Future.successful(Nil))

  def references(
      id: BuildTargetIdentifier,
      searchFiles: List[AbsolutePath],
      includeDefinition: Boolean,
      symbols: List[String],
      additionalAdjust: AdjustRange,
      isCancelled: () => Boolean,
  ): Future[List[ReferencesResult]] = {
    val filteredFiles = searchFiles.filter(_.isScalaOrJava)
    val results =
      if (symbols.isEmpty || filteredFiles.isEmpty) Future.successful(Nil)
      else
        withUncachedCompilers(id) { case (scalaCompiler, javaCompiler) =>
          val references = for {
            searchFile <- filteredFiles
            if !isCancelled()
          } yield {
            val uri = searchFile.toURI
            val (input, _, adjust) =
              sourceAdjustments(uri.toString(), scalaCompiler.scalaVersion())
            val requestParams = new internal.pc.PcReferencesRequest(
              CompilerVirtualFileParams(
                uri,
                input.text,
              ),
              includeDefinition,
              JEither.forRight(symbols.head),
              symbols.tail.asJava,
            )
            val compilerToUse =
              if (searchFile.isScala) scalaCompiler else javaCompiler
            compilerToUse
              .references(requestParams)
              .asScala
              .map(
                _.asScala
                  .map(
                    adjust
                      .adjustReferencesResult(_, additionalAdjust, input.text)
                  )
                  .toList
              )
          }
          Future.sequence(references).map(_.flatten)
        }
          .map(_.getOrElse(Nil))

    results
      .map { res =>
        scribe.debug(
          s"PC references found: ${res.size}: ${res.mkString("\n")}"
        )
        res
      }
  }

  def extractMethod(
      doc: TextDocumentIdentifier,
      range: LspRange,
      extractionPos: LspPosition,
      token: CancelToken,
  ): Future[ju.List[TextEdit]] = {
    withPCAndAdjustLsp(doc.getUri(), range, extractionPos) {
      (pc, metaRange, metaExtractionPos, adjust) =>
        val rangeParams = CompilerRangeParamsUtils.fromPos(
          metaRange,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
        val extractionOffsetParams =
          CompilerOffsetParamsUtils.fromPos(metaExtractionPos, token)
        val result =
          if (
            pc.supportedCodeActions()
              .contains(CodeActionId.ImplementAbstractMembers)
          )
            pc.codeAction(
              rangeParams,
              CodeActionId.ExtractMethod,
              ju.Optional.of(extractionOffsetParams),
            )
          else
            pc.extractMethod(
              rangeParams,
              extractionOffsetParams,
            )

        result.asScala
          .map { edits =>
            adjust.adjustTextEdits(edits)
          }
    }
  }.getOrElse(Future.successful(Nil.asJava))

  def convertToNamedArguments(
      position: TextDocumentPositionParams,
      argIndices: ju.List[Integer],
      token: CancelToken,
  ): Future[ju.List[TextEdit]] = {
    withPCAndAdjustLsp(position) { (pc, pos, adjust) =>
      val offset =
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.ConvertToNamedArguments)
        )
          pc.codeAction(
            offset,
            CodeActionId.ConvertToNamedArguments,
            ju.Optional.of(argIndices),
          )
        else
          pc.convertToNamedArguments(offset, argIndices)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
  }.getOrElse(Future.successful(Nil.asJava))

  def implementAbstractMembers(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[ju.List[TextEdit]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val offsetParams = CompilerOffsetParamsUtils.fromPos(
        pos,
        token,
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
      )

      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.ImplementAbstractMembers)
        )
          pc.codeAction(
            offsetParams,
            CodeActionId.ImplementAbstractMembers,
            None.asJava,
          )
        else
          pc.implementAbstractMembers(offsetParams)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
  }.getOrElse(Future.successful(Nil.asJava))

  def codeAction(
      params: TextDocumentPositionParams,
      token: CancelToken,
      codeActionId: String,
      codeActionPayload: Option[Object],
  ): Future[ju.List[TextEdit]] = {
    // disable code actions completely for Twirl templates
    val isTwirl = params.getTextDocument.getUri.isTwirlTemplate
    if (isTwirl) {
      Future.successful(Nil.asJava)
    } else {
      withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
        pc.codeAction(
          CompilerOffsetParamsUtils.fromPos(
            pos,
            token,
            outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
          ),
          codeActionId,
          codeActionPayload.asJava,
        ).asScala
          .map { edits =>
            adjust.adjustTextEdits(edits)
          }
      }.getOrElse(Future.successful(Nil.asJava))
    }
  }

  def supportedCodeActions(path: AbsolutePath): ju.List[String] = {
    loadCompiler(path).map { pc =>
      pc.supportedCodeActions()
    }
  }.getOrElse(Nil.asJava)

  def hover(
      params: HoverExtParams,
      token: CancelToken,
  ): Future[Option[HoverSignature]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.hover(
        CompilerRangeParamsUtils.offsetOrRange(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
      ).asScala
        .map(_.asScala.map { hover => adjust.adjustHoverResp(hover) })
    }
  }.getOrElse(Future.successful(None))

  def prepareRename(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[ju.Optional[LspRange]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.prepareRename(
        CompilerRangeParamsUtils.offsetOrRange(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
      ).asScala
        .map { range =>
          range.map(adjust.adjustRange(_))
        }
    }
  }.getOrElse(Future.successful(None.asJava))

  def rename(
      params: RenameParams,
      token: CancelToken,
  ): Future[ju.List[TextEdit]] = {
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.rename(
        CompilerRangeParamsUtils.offsetOrRange(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        ),
        params.getNewName(),
      ).asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
  }.getOrElse(Future.successful(Nil.asJava))

  def definition(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[DefinitionResult] = {
    definition(
      params = params,
      token = token,
      Compilers.DefinitionMode.Definition,
    )
  }

  def declaration(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[DefinitionResult] =
    definition(
      params = params,
      token = token,
      Compilers.DefinitionMode.Declaration,
    )

  def typeDefinition(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[DefinitionResult] = {
    definition(
      params = params,
      token = token,
      Compilers.DefinitionMode.TypeDefinition,
    )
  }

  def info(
      path: AbsolutePath,
      symbol: String,
  ): Future[Option[PcSymbolInformation]] = {
    loadCompiler(path, forceScala = true)
      .map(
        _.info(symbol).asScala
          .map(_.asScala.map(PcSymbolInformation.from))
      )
      .getOrElse(Future(None))
  }

  def info(
      id: BuildTargetIdentifier,
      symbol: String,
  ): Future[Option[PcSymbolInformation]] = {
    loadCompiler(id)
      .map(
        _.info(symbol).asScala
          .map(_.asScala.map(PcSymbolInformation.from))
      )
      .getOrElse(Future(None))
  }

  private def definition(
      params: TextDocumentPositionParams,
      token: CancelToken,
      mode: Compilers.DefinitionMode,
  ): Future[DefinitionResult] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val paramsWithOutline = CompilerOffsetParamsUtils.fromPos(
        pos,
        token,
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
      )

      val defResult =
        mode match {
          case Compilers.DefinitionMode.Definition =>
            pc.definition(paramsWithOutline)
          case Compilers.DefinitionMode.Declaration =>
            pc.declaration(paramsWithOutline)
          case Compilers.DefinitionMode.TypeDefinition =>
            pc.typeDefinition(paramsWithOutline)
        }

      for {
        c <- defResult.asScala
        originalUri = paramsWithOutline.uri
        locations = c.locations()
        resolvedLocations <-
          if (c.isResolved()) {
            val adjustable = locations.asScala.filter(loc =>
              originalUri.toString == loc.getUri()
            )
            adjust.adjustLocations(adjustable.asJava).asScala.toSeq
            Future.successful(locations.asScala)
          } else
            locateInsideDecompiledJar(c.symbol(), c.locations().asScala.toSeq)
      } yield {
        val definitionPaths =
          resolvedLocations.map(_.getUri().toAbsolutePath).toSet
        val definitionPath =
          if (definitionPaths.size == 1) Some(definitionPaths.head)
          else None
        DefinitionResult(
          resolvedLocations.asJava,
          c.symbol(),
          definitionPath,
          None,
          c.symbol(),
        )
      }
    }.getOrElse(Future.successful(DefinitionResult.empty))

  /**
   * Returns the presentation compiler's information on `symbol`, the SemanticDB
   * symbol at the position. SemanticDB and the presentation compiler can number
   * the overloads of a method differently. For an overloaded method, returns
   * the information on the overload that the presentation compiler finds at the
   * position. Returns `None` if that is not an overload of `symbol`.
   */
  def referencedInfo(
      params: TextDocumentPositionParams,
      symbol: String,
  ): Future[Option[PcSymbolInformation]] = Future.delegate {
    val path = params.getTextDocument.getUri.toAbsolutePath
    info(path, symbol).flatMap { found =>
      if (found.exists(_.alternativeSymbols.isEmpty)) Future.successful(found)
      else if (path.isScalaFilename)
        definition(params, EmptyCancelToken).flatMap { result =>
          val referenced = result.symbol
          if (referenced == symbol) Future.successful(found)
          else if (
            referenced.isGlobal && referenced.owner == symbol.owner &&
            referenced.desc.name == symbol.desc.name
          ) info(path, referenced)
          else Future.successful(None)
        }
      else Future.successful(None)
    }
  }

  def locateInsideDecompiledJar(
      symbol: String,
      locations: Seq[l.Location],
  ): Future[Seq[l.Location]] = {
    if (locations.isEmpty || !locations.head.getUri().endsWith(".class"))
      return Future.successful(Nil)

    scribe.debug(s"locateInsideDecompiledJar: $symbol, $locations")
    val decoder = DecompileBytecode.cfr
    val uri = locations.head.getUri()
    val pathClass = uri.stripSuffix(".class").toAbsolutePath
    for {
      decompiledCode <- decoder.decompilePath(
        pathClass,
        buildTargets.allWorkspaceJars.toList,
      )
    } yield {
      decompiledCode match {
        case Left(error) =>
          scribe.error(s"Error decompiling $pathClass: $error")
          Nil
        case Right(code) =>
          scribe.debug(s"Decompiled code length: ${code.length}")
          val index = mtags().index(
            Input.VirtualFile(s"$pathClass.java", code),
            m.dialects.Scala213,
          )
          val occurrences = index.occurrences.filter(sym =>
            sym.role == s.SymbolOccurrence.Role.DEFINITION && sym.symbol == symbol
          )
          if (occurrences.isEmpty) {
            scribe.warn(
              s"No occurrences found for symbol $symbol in decompiled $pathClass"
            )
            // return unchanged locations so we can at least open the file at the wrong position
            locations
          } else
            occurrences.map { occ =>
              new l.Location(uri.toString, occ.range.get.toLsp)
            }.toSeq
      }
    }

  }

  def signatureHelp(
      params: TextDocumentPositionParams,
      token: CancelToken,
  ): Future[SignatureHelp] =
    withPCAndAdjustLsp(params) { (pc, pos, _) =>
      pc.signatureHelp(
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
        )
      ).asScala
    }.getOrElse(Future.successful(new SignatureHelp()))

  def signatureHelp(
      id: BuildTargetIdentifier,
      offsetParams: CompilerOffsetParams,
  ): Future[SignatureHelp] =
    loadCompiler(id)
      .map { pc =>
        pc.signatureHelp(offsetParams).asScala
      }
      .getOrElse(Future.successful(new SignatureHelp()))

  def selectionRange(
      params: SelectionRangeParams,
      token: CancelToken,
  ): Future[ju.List[SelectionRange]] = {
    withPCAndAdjustLsp(params) { (pc, positions) =>
      val offsetPositions: ju.List[OffsetParams] =
        positions.map(
          CompilerOffsetParamsUtils.fromPos(
            _,
            token,
            outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
          )
        )
      pc.selectionRange(offsetPositions).asScala
    }.getOrElse(Future.successful(Nil.asJava))
  }

  def getTasty(
      buildTargetId: BuildTargetIdentifier,
      path: AbsolutePath,
  ): Option[Future[String]] = {
    loadCompiler(buildTargetId).map(
      _.getTasty(
        path.toURI,
        config.isHttpEnabled(),
      ).asScala
    )
  }

  /**
   * Gets presentation compiler for a file.
   * @param path for which presentation compiler should be loaded,
   *             resolves build target based on this file
   * @param forceScala if should use Scala pc for `.java` files that are in a Scala build target,
   *                   useful when Scala pc can handle Java files and Java pc implementation of a feature is missing
   */
  def loadCompiler(
      path: AbsolutePath,
      forceScala: Boolean = false,
      requireBuildTargetClasspath: Boolean = false,
  ): Option[PresentationCompiler] = {

    def fromBuildTarget: Option[PresentationCompiler] = {
      val target = buildTargets
        .inverseSources(path)
        .orElse(protoGeneratedJavaTarget(path))

      target match {
        case None =>
          if (requireBuildTargetClasspath) None
          else {
            val tmpDirectory = workspace.resolve(Directories.tmp)
            val scalaVersion =
              scalaVersionSelector.fallbackScalaVersion()
            if (
              !path.toNIO.startsWith(tmpDirectory.toNIO)
              // don't spam the log with the same message about the same file
              && !lastPathWithFallbackCompiler.contains(path)
            ) {
              scribe.debug(
                s"no build target found for $path, try syncing the file for full IDE support." +
                  s" Using presentation compiler with project's scala-library version: ${scalaVersion}"
              )
              lastPathWithFallbackCompiler = Some(path)
            }
            Some(fallbackCompiler(path))
          }
        case Some(value) =>
          if (path.isScalaFilename)
            loadCompiler(value, requireBuildTargetClasspath)
              .orElse {
                if (requireBuildTargetClasspath) None
                else Some(fallbackCompiler(path))
              }
          else if (path.isJavaFilename && forceScala)
            loadCompiler(value, requireBuildTargetClasspath)
              .orElse(loadJavaCompiler(value, requireBuildTargetClasspath))
          else if (path.isJavaFilename)
            loadJavaCompiler(value, requireBuildTargetClasspath)
          else None
      }
    }

    if (path.isProtoFilename) loadProtoCompiler()
    else if (!path.isScalaFilename && !path.isJavaFilename) None
    else if (path.isWorksheet)
      loadWorksheetCompiler(path).orElse(fromBuildTarget)
    else fromBuildTarget
  }

  /**
   * A Java file materialized from a proto outline belongs to no build target;
   * route it to the target that owns the `.proto` file it was generated from,
   * so that code navigation inside it uses a presentation compiler that can
   * resolve the other proto-generated classes instead of the bare fallback
   * compiler.
   */
  private def protoGeneratedJavaTarget(
      path: AbsolutePath
  ): Option[BuildTargetIdentifier] = {
    if (!path.isJavaFilename) None
    else {
      ProtoGeneratedJavaFiles.protoPathFor(workspace, path).flatMap {
        protoPath =>
          // The materialized outline may have been deleted since it was first
          // generated (`.metals` clean, `git clean`, editor reload); recreate
          // it so code intelligence inside it keeps working.
          ProtoGeneratedJavaFiles.regenerateIfMissing(
            workspace,
            path,
            protoPath,
            mbtWorkspaceSymbolProvider.protoJavaOutlines(protoPath),
          )
          buildTargets.inverseSources(protoPath)
      }
    }
  }

  def loadWorksheetCompiler(
      path: AbsolutePath
  ): Option[PresentationCompiler] = {
    worksheetProvider.getWorksheetPCData(path).flatMap { data =>
      maybeRestartWorksheetPresentationCompiler(path, data)
      worksheetsCache.get(path).map(_.await)
    }
  }

  private def maybeRestartWorksheetPresentationCompiler(
      path: AbsolutePath,
      data: WorksheetPcData,
  ): Unit = {
    val previousDigest = worksheetsDigests.getOrElse(path, "")
    if (data.digest != previousDigest) {
      worksheetsDigests.put(path, data.digest)
      restartWorksheetPresentationCompiler(
        path,
        data.classpath,
        data.dependencies,
      )
    }
  }

  private def restartWorksheetPresentationCompiler(
      path: AbsolutePath,
      classpath: List[Path],
      sources: List[Path],
  ): Unit = {
    val created: Option[Unit] = for {
      targetId <- buildTargets.inverseSources(path)
      scalaTarget <- buildTargets.scalaTarget(targetId)
      scalaVersion = scalaTarget.scalaVersion
      mtags <- {
        val result = mtagsResolver.resolve(scalaVersion)
        if (result.isEmpty) {
          scribe.warn(s"unsupported Scala ${scalaVersion}")
        }
        result
      }
    } yield {
      jworksheetsCache.put(
        path,
        workDoneProgress.trackBlocking(
          s"${config.icons().sync}Loading worksheet presentation compiler"
        ) {
          ScalaLazyCompiler.forWorksheet(
            scalaTarget,
            mtags,
            classpath,
            sources,
            search,
            completionItemPriority(),
            serverConfig.compilers.sourcePathMode,
          )
        },
      )
    }

    created.getOrElse {
      jworksheetsCache.put(
        path, {
          val scalaVersion =
            scalaVersionSelector.fallbackScalaVersion()
          StandaloneCompiler(
            scalaVersion,
            classpath,
            sources,
            Some(search),
            completionItemPriority(),
            serverConfig.compilers.sourcePathMode,
          )
        },
      )
    }
  }

  private def loadJavaCompiler(
      targetId: BuildTargetIdentifier,
      requireBuildTargetClasspath: Boolean = false,
  ): Option[PresentationCompiler] = {
    buildTargets.jvmTarget(targetId, scalaPreferred = false).map { javaTarget =>
      val compiler = jcache
        .computeIfAbsent(
          PresentationCompilerKey.JavaBuildTarget(targetId),
          { _ =>
            workDoneProgress.trackBlocking(
              s"${config.icons().sync}Loading presentation compiler"
            ) {
              JavaLazyCompiler(javaTarget, search, completionItemPriority())
            }
          },
        )
      if (requireBuildTargetClasspath)
        compiler.awaitBuildTargetCompiler(
          scala.concurrent.duration.Duration(
            config.initialConfig.compilers.timeoutDelay,
            config.initialConfig.compilers.timeoutUnit,
          )
        )
      else compiler.await
    }
  }

  private def protoCompiler: PresentationCompiler = {
    ProtoPresentationCompiler(
      buildTargetId = "",
      importPaths = Nil,
      search = search,
      ec = ec,
      sh = Some(sh),
      workspace = Some(workspace.toNIO),
    ).withConfiguration(
      config.initialConfig.compilers.copy(
        emitDiagnostics = true,
        protobufLspEnabled = userConfig().protobufLspEnabled,
      )
    )
  }

  private def loadProtoCompiler(): Option[PresentationCompiler] = {
    Some(protoCompiler)
  }

  private def loadCompiler(
      targetId: BuildTargetIdentifier
  ): Option[PresentationCompiler] =
    loadCompiler(targetId, requireBuildTargetClasspath = false)

  private def loadCompiler(
      targetId: BuildTargetIdentifier,
      requireBuildTargetClasspath: Boolean,
  ): Option[PresentationCompiler] =
    withKeyAndDefault(targetId) { case (key, getCompiler) =>
      def loadInitialFiles(pc: PresentationCompiler): PresentationCompiler = {
        val sources = buildTargets.buildTargetSources(targetId)
        val modifiedFiles =
          buffers.open.filter(buf => sources.exists(buf.startWith)).toList

        modifiedFiles.foreach(path =>
          didChangePc(
            path,
            shouldReturnDiagnostics = false,
          )
        )
        pc
      }

      var newCompiler = false

      // in case of a restart, the presentation compiler should know all files that have been modified
      // and use their up to date contents when type checking
      val compiler = jcache
        .computeIfAbsent(key, { _ => newCompiler = true; getCompiler() })
      val pc =
        if (requireBuildTargetClasspath)
          compiler.awaitBuildTargetCompiler(
            scala.concurrent.duration.Duration(
              config.initialConfig.compilers.timeoutDelay,
              config.initialConfig.compilers.timeoutUnit,
            )
          )
        else compiler.await
      Option(if (newCompiler) loadInitialFiles(pc) else pc)
    }

  private def withKeyAndDefault[T](
      targetId: BuildTargetIdentifier
  )(
      f: (PresentationCompilerKey, () => MtagsPresentationCompiler) => Option[T]
  ): Option[T] = {
    buildTargets.scalaTarget(targetId).flatMap { scalaTarget =>
      val scalaVersion = scalaTarget.scalaVersion
      mtagsResolver.resolve(scalaVersion) match {
        case Some(mtags) =>
          def default() =
            workDoneProgress.trackBlocking(
              s"${config.icons().sync}Loading presentation compiler"
            ) {
              ScalaLazyCompiler(
                scalaTarget,
                mtags,
                search,
                completionItemPriority(),
                serverConfig.compilers.sourcePathMode,
              )
            }
          val key =
            PresentationCompilerKey.ScalaBuildTarget(scalaTarget.info.getId)
          f(key, default)
        case None =>
          scribe.warn(s"unsupported Scala ${scalaTarget.scalaVersion}")
          None
      }
    }
  }

  private def withUncachedCompilers[T](
      targetId: BuildTargetIdentifier
  )(
      f: (PresentationCompiler, PresentationCompiler) => Future[T]
  ): Future[Option[T]] = {
    val result = withKeyAndDefault(targetId) { case (key, getCompiler) =>
      val javaCompiler = loadJavaCompiler(targetId)
      val (out, shouldShutdown) = Option(jcache.get(key))
        .map((_, false))
        .getOrElse((getCompiler(), true))
      if (shouldShutdown)
        scribe.debug(s"starting uncached presentation compiler for $targetId")
      val compiler = Option(out.await)
      val result = compiler.flatMap { pc =>
        javaCompiler.map { jc =>
          f(pc, jc)
        }
      }
      if (shouldShutdown) {
        result match {
          case Some(future) =>
            future.onComplete { _ =>
              compiler.foreach(_.shutdown())
              javaCompiler.foreach(_.shutdown())
            }
          case None =>
            compiler.foreach(_.shutdown())
            javaCompiler.foreach(_.shutdown())
        }
      }
      result
    }
    result match {
      case Some(future) => future.map(Some(_))
      case None => Future.successful(None)
    }
  }

  private def withPCAndAdjustLsp[T](
      params: SelectionRangeParams
  )(
      fn: (PresentationCompiler, ju.List[Position]) => T
  ): Option[T] = {
    val path = params.getTextDocument.getUri.toAbsolutePath
    loadCompiler(path).map { compiler =>
      val input = path
        .toInputFromBuffers(buffers)
        .copy(path = params.getTextDocument.getUri)

      val positions =
        params.getPositions().asScala.flatMap(_.toMeta(input)).asJava

      fn(compiler, positions)
    }
  }

  private def withPCAndAdjustLsp[T](
      params: TextDocumentPositionParams
  )(
      fn: (PresentationCompiler, Position, AdjustLspData) => T
  ): Option[T] = {
    val path = params.getTextDocument.getUri.toAbsolutePath
    loadCompiler(path).flatMap { compiler =>
      val (input, pos, adjust) =
        sourceAdjustments(
          params,
          compiler.scalaVersion(),
        )
      pos
        .toMeta(input)
        .map(metaPos => fn(compiler, metaPos, adjust))
    }
  }

  private def withPCAndAdjustLsp[T](
      params: InlayHintParams
  )(
      fn: (PresentationCompiler, Position, AdjustLspData) => T
  ): Option[T] = {
    val path = params.getTextDocument.getUri.toAbsolutePath
    loadCompiler(path).flatMap { case compiler =>
      val (input, pos, adjust) =
        sourceAdjustments(
          params,
          compiler.scalaVersion(),
        )
      pos
        .toMeta(input)
        .map(metaPos => fn(compiler, metaPos, adjust))
    }
  }

  private def withPCAndAdjustLsp[T](
      uri: String,
      range: LspRange,
      extractionPos: LspPosition,
  )(
      fn: (
          PresentationCompiler,
          Position,
          Position,
          AdjustLspData,
      ) => T
  ): Option[T] = {
    val path = uri.toAbsolutePath
    loadCompiler(path).flatMap { compiler =>
      val (input, adjustRequest, adjustResponse) =
        sourceAdjustments(
          uri,
          compiler.scalaVersion(),
        )
      for {
        metaRange <- new LspRange(
          adjustRequest(range.getStart()),
          adjustRequest(range.getEnd()),
        ).toMeta(input)
        metaExtractionPos <- adjustRequest(extractionPos).toMeta(input)
      } yield fn(
        compiler,
        metaRange,
        metaExtractionPos,
        adjustResponse,
      )
    }
  }

  private def withPCAndAdjustLsp[T](
      params: HoverExtParams
  )(
      fn: (
          PresentationCompiler,
          Position,
          AdjustLspData,
      ) => T
  ): Option[T] = {

    val path = params.textDocument.getUri.toAbsolutePath
    loadCompiler(path).flatMap { compiler =>
      if (params.range != null) {
        val (input, range, adjust) = sourceAdjustments(
          params,
          compiler.scalaVersion(),
        )
        range.toMeta(input).map(fn(compiler, _, adjust))

      } else {
        val positionParams =
          new TextDocumentPositionParams(
            params.textDocument,
            params.getPosition,
          )
        val (input, pos, adjust) = sourceAdjustments(
          positionParams,
          compiler.scalaVersion(),
        )
        pos.toMeta(input).map(fn(compiler, _, adjust))
      }
    }
  }

  private def sourceAdjustments(
      params: TextDocumentPositionParams,
      scalaVersion: String,
  ): (Input.VirtualFile, LspPosition, AdjustLspData) = {
    val (input, adjustRequest, adjustResponse) = sourceAdjustments(
      params.getTextDocument().getUri(),
      scalaVersion,
    )
    (input, adjustRequest(params.getPosition()), adjustResponse)
  }

  private def sourceAdjustments(
      params: InlayHintParams,
      scalaVersion: String,
  ): (Input.VirtualFile, LspRange, AdjustLspData) = {
    val (input, adjustRequest, adjustResponse) = sourceAdjustments(
      params.getTextDocument.getUri(),
      scalaVersion,
    )
    val start = params.getRange.getStart()
    val end = params.getRange.getEnd()
    val newRange = new LspRange(adjustRequest(start), adjustRequest(end))
    (input, newRange, adjustResponse)
  }

  private def sourceAdjustments(
      params: HoverExtParams,
      scalaVersion: String,
  ): (Input.VirtualFile, LspRange, AdjustLspData) = {
    val (input, adjustRequest, adjustResponse) = sourceAdjustments(
      params.textDocument.getUri(),
      scalaVersion,
    )
    val start = params.range.getStart()
    val end = params.range.getEnd()
    val newRange = new LspRange(adjustRequest(start), adjustRequest(end))
    (input, newRange, adjustResponse)
  }

  private def sourceAdjustments(
      uri: String,
      scalaVersion: String,
  ): (Input.VirtualFile, LspPosition => LspPosition, AdjustLspData) = {
    val path = uri.toAbsolutePath
    sourceMapper.pcMapping(path, scalaVersion)
  }

  private def toDebugCompletionType(
      kind: CompletionItemKind
  ): d.CompletionItemType = {
    kind match {
      case CompletionItemKind.Constant => d.CompletionItemType.VALUE
      case CompletionItemKind.Value => d.CompletionItemType.VALUE
      case CompletionItemKind.Keyword => d.CompletionItemType.KEYWORD
      case CompletionItemKind.Class => d.CompletionItemType.CLASS
      case CompletionItemKind.TypeParameter => d.CompletionItemType.CLASS
      case CompletionItemKind.Operator => d.CompletionItemType.FUNCTION
      case CompletionItemKind.Field => d.CompletionItemType.FIELD
      case CompletionItemKind.Method => d.CompletionItemType.METHOD
      case CompletionItemKind.Unit => d.CompletionItemType.UNIT
      case CompletionItemKind.Enum => d.CompletionItemType.ENUM
      case CompletionItemKind.Interface => d.CompletionItemType.INTERFACE
      case CompletionItemKind.Constructor => d.CompletionItemType.CONSTRUCTOR
      case CompletionItemKind.Folder => d.CompletionItemType.FILE
      case CompletionItemKind.Module => d.CompletionItemType.MODULE
      case CompletionItemKind.EnumMember => d.CompletionItemType.ENUM
      case CompletionItemKind.Snippet => d.CompletionItemType.SNIPPET
      case CompletionItemKind.Function => d.CompletionItemType.FUNCTION
      case CompletionItemKind.Color => d.CompletionItemType.COLOR
      case CompletionItemKind.Text => d.CompletionItemType.TEXT
      case CompletionItemKind.Property => d.CompletionItemType.PROPERTY
      case CompletionItemKind.Reference => d.CompletionItemType.REFERENCE
      case CompletionItemKind.Variable => d.CompletionItemType.VARIABLE
      case CompletionItemKind.Struct => d.CompletionItemType.MODULE
      case CompletionItemKind.File => d.CompletionItemType.FILE
      case _ => d.CompletionItemType.TEXT
    }
  }

  private def toDebugCompletionItem(
      item: CompletionItem,
      adjustStart: Int,
      insertTextPosition: Position.Range,
  ): d.CompletionItem = {
    val debugItem = new d.CompletionItem()
    debugItem.setLabel(item.getLabel())
    val (newText, range) = Option(item.getTextEdit()).map(_.asScala) match {
      case Some(Left(textEdit)) =>
        (textEdit.getNewText, textEdit.getRange)
      case Some(Right(insertReplace)) =>
        (insertReplace.getNewText, insertReplace.getReplace)
      case None =>
        Option(item.getInsertText()).orElse(Option(item.getLabel())) match {
          case Some(text) =>
            (text, insertTextPosition.toLsp)
          case None =>
            throw new RuntimeException(
              "Completion item does not contain expected data"
            )
        }
    }
    val start = range.getStart().getCharacter + adjustStart

    val length = range.getEnd().getCharacter() - range.getStart().getCharacter()
    debugItem.setLength(length)

    // remove snippets, since they are not supported in DAP
    val fullText = newText.replaceAll("\\$[1-9]+", "")

    val selection = fullText.indexOf("$0")

    // Find the spot for the cursor
    if (selection >= 0) {
      debugItem.setSelectionStart(selection)
    }

    debugItem.setDetail(item.getDetail())
    debugItem.setText(fullText.replace("$0", ""))
    debugItem.setStart(start)
    debugItem.setType(toDebugCompletionType(item.getKind()))
    debugItem.setSortText(item.getFilterText())
    debugItem
  }

  /** Acquire receiver and selected-callable evidence in the evaluated Java target. */
  def javaReceiverTypes(
      params: JavaReceiverTypesParams,
      cancelToken: CancelToken,
      dependencyParams: Option[JavaDependencyBodiesParams] = None,
      compiledOrigins: Boolean = false,
  ): Future[com.google.gson.JsonObject] = {
    import scala.meta.internal.jpc.JavaPresentationCompiler
    import scala.meta.internal.jpc.JavaReceiverTarget

    def unavailable(reason: String) =
      Future.successful(
        if (compiledOrigins) JavaCompiledOrigins.unavailable(reason)
        else if (dependencyParams.isDefined)
          JavaDependencyBodies.unavailable(reason)
        else JavaReceiverTypes.unavailable(reason)
      )

    if (
      !JavaReceiverTypes.valid(params) ||
      (compiledOrigins && dependencyParams.isDefined) ||
      dependencyParams.exists(p =>
        !JavaDependencyBodies.valid(p) || p.receiverParams != params
      )
    ) unavailable("INVALID_REQUEST")
    else {
      val path = params.uri.toAbsolutePath
      val targetId = new BuildTargetIdentifier(params.buildTargetId)
      val target = buildTargets.javaTarget(targetId)
      if (!buildTargets.inverseSourcesAll(path).contains(targetId))
        unavailable("BUILD_TARGET_MISMATCH")
      else
        target match {
          case Some(javaTarget)
              if javaTarget.options.size > 256 || javaTarget.options.exists(
                _.length > 4096
              ) =>
            unavailable("EVALUATED_JAVA_OPTIONS_OVERSIZE")
          case Some(javaTarget) if javaTarget.releaseVersion.nonEmpty =>
            buildTargets.targetClasspath(targetId, Promise[Unit]()) match {
              case None => unavailable("BUILD_TARGET_CLASSPATH_UNAVAILABLE")
              case Some(classpath) =>
                classpath.flatMap { _ =>
                  cancelToken.checkCanceled()
                  if (
                    !path.isFile || java.nio.file.Files.size(
                      path.toNIO
                    ) > JavaReceiverTypes.MaxSourceBytes
                  )
                    unavailable("SOURCE_UNAVAILABLE_OR_OVERSIZE")
                  else {
                    val text = path.toInputFromBuffers(buffers).text
                    if (text.length > JavaReceiverTypes.MaxSourceBytes)
                      unavailable("SOURCE_UNAVAILABLE_OR_OVERSIZE")
                    else
                      loadJavaCompiler(
                        targetId,
                        requireBuildTargetClasspath = true,
                      ) match {
                        case Some(pc: JavaPresentationCompiler)
                            if (dependencyParams.isDefined || compiledOrigins) &&
                              (pc.classpath.size > 4096 ||
                                pc.classpath
                                  .map(_.toString.length.toLong)
                                  .sum > 128 * 1024) =>
                          unavailable("CLASSPATH_IDENTITY_BUDGET")
                        case Some(pc: JavaPresentationCompiler)
                            if dependencyParams.exists(p =>
                              p.phase == "ACQUIRE" && p.compilerClasspathSha256 !=
                                JavaReceiverTypes.optionsHash(
                                  pc.classpath
                                    .map(
                                      _.toAbsolutePath.normalize().toString
                                    )
                                    .toList
                                )
                            ) =>
                          unavailable("CLASSPATH_CHANGED")
                        case Some(pc: JavaPresentationCompiler) =>
                          // A separate receiver compiler takes evaluated javac options even
                          // for mixed Scala targets. Never mutate the feature-gated PC.
                          JavaReceiverTypes.compilerOptions(
                            javaTarget.options
                          ) match {
                            case Left(reason) => unavailable(reason)
                            case Right(options) =>
                              val owned = pc.copy(options = options)
                              val input: VirtualFileParams =
                                CompilerVirtualFileParams(
                                  path.toURI,
                                  text,
                                  token = cancelToken,
                                )
                              val targets = params.targets.asScala.map {
                                range =>
                                  JavaReceiverTarget(
                                    path.toURI,
                                    params.sourceSha256,
                                    range.startUtf16,
                                    range.endUtf16,
                                  )
                              }
                              val acquired = dependencyParams match {
                                case Some(dependency) =>
                                  JavaDependencyContext.run(
                                    dependency,
                                    owned.classpath,
                                    text,
                                    cancelToken,
                                  ) {
                                    owned
                                      .javaDependencyBodiesExperimental(
                                        List(input).asJava,
                                        targets.asJava,
                                        dependency.maxInventoryEntries,
                                      )
                                      .asScala
                                  }
                                case None =>
                                  if (compiledOrigins)
                                    JavaDependencyContext.runCompiled(
                                      params.sourceSha256,
                                      owned.classpath,
                                      text,
                                      cancelToken,
                                    ) {
                                      val before = JavaCompiledOrigins.capture(
                                        buildTargets,
                                        targetId,
                                        cancelToken,
                                      )
                                      owned
                                        .javaCompiledOriginsExperimental(
                                          List(input).asJava,
                                          targets.asJava,
                                        )
                                        .asScala
                                        .map { response =>
                                          JavaCompiledClassfiles.enrich(
                                            JavaCompiledOrigins.correlate(
                                              response,
                                              before,
                                              JavaCompiledOrigins.capture(
                                                buildTargets,
                                                targetId,
                                                cancelToken,
                                              ),
                                            ),
                                            owned.classpath,
                                            cancelToken,
                                          )
                                        }
                                    }
                                  else
                                    owned
                                      .javaReceiverTypes(
                                        List(input).asJava,
                                        targets.asJava,
                                      )
                                      .asScala
                              }
                              acquired
                                .map { result =>
                                  val evaluatedOptions =
                                    new com.google.gson.JsonArray()
                                  javaTarget.options.foreach(
                                    evaluatedOptions.add
                                  )
                                  result.add(
                                    "evaluatedCompilerOptions",
                                    evaluatedOptions,
                                  )
                                  result.addProperty(
                                    "javaRelease",
                                    javaTarget.releaseVersion.getOrElse(""),
                                  )
                                  result.addProperty(
                                    "compilerOptionsSha256",
                                    JavaReceiverTypes
                                      .optionsHash(options),
                                  )
                                  result.addProperty(
                                    "evaluatedCompilerOptionsSha256",
                                    JavaReceiverTypes
                                      .optionsHash(javaTarget.options),
                                  )
                                  result.addProperty(
                                    "compilerOptionsProfile",
                                    JavaReceiverTypes.OptionsProfile,
                                  )
                                  dependencyParams.foreach { dependency =>
                                    result.addProperty(
                                      "schemaVersion",
                                      JavaDependencyBodies.SchemaVersion,
                                    )
                                    val entries = owned.classpath.map(
                                      _.toAbsolutePath.normalize().toString
                                    )
                                    val values = new com.google.gson.JsonArray()
                                    entries.foreach(values.add)
                                    result.add("compilerClasspath", values)
                                    result.addProperty(
                                      "compilerClasspathSha256",
                                      JavaReceiverTypes
                                        .optionsHash(entries.toList),
                                    )
                                    result.addProperty(
                                      "inventoryLimit",
                                      dependency.maxInventoryEntries,
                                    )
                                  }
                                  if (
                                    evaluatedOptions.toString
                                      .getBytes(
                                        java.nio.charset.StandardCharsets.UTF_8
                                      )
                                      .length > 16 * 1024
                                  )
                                    if (compiledOrigins)
                                      JavaCompiledOrigins.unavailable(
                                        "EVALUATED_JAVA_OPTIONS_OVERSIZE"
                                      )
                                    else if (dependencyParams.isDefined)
                                      JavaDependencyBodies.unavailable(
                                        "EVALUATED_JAVA_OPTIONS_OVERSIZE"
                                      )
                                    else
                                      JavaReceiverTypes.unavailable(
                                        "EVALUATED_JAVA_OPTIONS_OVERSIZE"
                                      )
                                  else result
                                }
                                .andThen { case _ => owned.shutdown() }
                          }
                        case _ => unavailable("JAVA_COMPILER_UNAVAILABLE")
                      }
                  }
                }
            }
          case _ => unavailable("EVALUATED_JAVA_RELEASE_UNAVAILABLE")
        }
    }
  }

  // The PC object owns frozen target/classpath/configuration identity. Never
  // share retained compiler documents across independently loaded contexts.
  private[metals] def semanticdbCompilerContext(
      path: AbsolutePath,
      useFallbackCompiler: Boolean,
      requireBuildTargetClasspath: Boolean = false,
  ): Option[PresentationCompiler] =
    if (useFallbackCompiler && path.isScalaOrJava)
      Some(fallbackCompilerForTarget(path))
    else
      loadCompiler(
        path,
        requireBuildTargetClasspath = requireBuildTargetClasspath,
      )

  /**
   * Batch the semanticdb text documents for the given sources.
   *
   * @param sources list of sources to process
   * @param cancelToken cancel token to cancel the operation
   * @param timeout timeout after which partial results may be returned
   * @param useFallbackCompiler use fallback compiler to avoid starting many presentation compilers
   * @param requireBuildTargetClasspath wait for owning build targets' classpaths
   * @param shouldPruneSemanticdb whether to prune semanticdb for public symbols
   * @return Future[s.TextDocuments] containing the semanticdb text documents
   */
  def batchSemanticdbTextDocuments(
      sources: Seq[AbsolutePath],
      cancelToken: CancelToken,
      timeout: Duration,
      useFallbackCompiler: Boolean,
      requireBuildTargetClasspath: Boolean = false,
      shouldPruneSemanticdb: Boolean = false,
  ): Future[s.TextDocuments] = SemanticdbCancellation.during(cancelToken) {
    cancelClasspath =>
      def getCompiler(path: AbsolutePath): Option[PresentationCompiler] =
        semanticdbCompilerContext(
          path,
          useFallbackCompiler,
          requireBuildTargetClasspath,
        )

      val classpathReadiness =
        if (requireBuildTargetClasspath) {
          Future.sequence(sources.distinct.flatMap { source =>
            buildTargets
              .inverseSources(source)
              .orElse(protoGeneratedJavaTarget(source))
              .flatMap(target =>
                buildTargets.targetClasspath(target, cancelClasspath)
              )
          })
        } else Future.successful(Nil)

      classpathReadiness.flatMap { _ =>
        cancelToken.checkCanceled()
        val futures = for {
          (pc, paths) <- sources
            .flatMap { source =>
              cancelToken.checkCanceled()
              getCompiler(source).map(pc => (pc, source))
            }
            .groupBy(_._1)
        } yield {
          val params: Seq[(VirtualFileParams, AdjustLspData, AbsolutePath)] =
            paths.map { case (_, path) =>

              val (input, _, adjust) =
                sourceMapper.pcMapping(path, pc.scalaVersion())
              val params = CompilerVirtualFileParams(
                path.toURI,
                input.value,
                token = cancelToken,
                shouldReturnDiagnostics = true,
                shouldPruneSemanticdb = shouldPruneSemanticdb,
              )
              (params: VirtualFileParams, adjust, path)
            }

          if (pc.supportsBatchSemanticdbTextDocuments()) {
            val mapping = params.flatMap {
              // noop for normal files
              case (_, DefaultAdjustedData, _) =>
                None
              case (param, adjust, path) =>
                Some(
                  param.uri.toString() -> (
                    adjust,
                    path.toInputFromBuffers(buffers).value,
                  )
                )
            }.toMap

            pc.batchSemanticdbTextDocuments(params.map(_._1).asJava, timeout)
              .asScala
              .map(bytes =>
                s.TextDocuments.parseFrom(bytes).documents.map { case doc =>
                  mapping
                    .get(doc.uri.toString())
                    .map { case (adjust, originalText) =>
                      adjust.adjustTextDocument(doc, originalText)
                    }
                    .getOrElse(doc)
                }
              )
          } else {
            val all = for {
              (param, adjust, path) <- params
              doc = pc.semanticdbTextDocument(param)
            } yield doc.asScala.map { d =>
              val textDoc = s.TextDocument.parseFrom(d)
              adjust.adjustTextDocument(
                textDoc,
                path.toInputFromBuffers(buffers).value,
              )
            }
            Future.sequence(all).map { parsedDocs =>
              val targetRoot = buildTargets
                .jvmTarget(
                  new BuildTargetIdentifier(pc.buildTargetId())
                )
                .flatMap(_.getTargetroot)
                .getOrElse(workspace)

              parsedDocs
                .map { d =>
                  if (d.uri.startsWith("file:") || d.uri.startsWith("jar:"))
                    d
                  else
                    d.withUri(targetRoot.resolve(d.uri).toURI.toString())
                }
            }
          }
        }
        Future
          .sequence(futures)
          .map { docss =>
            s.TextDocuments(documents = docss.flatten.toSeq)
          }
      }
  }

  /** Experimental constructor export: owning build compiler only, no fallback. */
  def scalaConstructorEvidence(
      sources: Seq[AbsolutePath],
      cancelToken: CancelToken,
  ): Future[Seq[scala.meta.pc.ScalaConstructorEvidence]] = {
    val readiness = sources.distinct.flatMap { source =>
      buildTargets
        .inverseSources(source)
        .flatMap(target =>
          buildTargets.targetClasspath(target, Promise[Unit]())
        )
    }
    Future.sequence(readiness).flatMap { _ =>
      cancelToken.checkCanceled()
      Future.sequence(sources.map { source =>
        loadCompiler(source, requireBuildTargetClasspath = true) match {
          case Some(pc) =>
            val text = source.toInputFromBuffers(buffers).text
            if (
              text
                .getBytes(java.nio.charset.StandardCharsets.UTF_8)
                .length > 4 * 1024 * 1024
            )
              Future.successful(
                scala.meta.pc.ScalaConstructorEvidence.unavailable(
                  source.toURI.toString,
                  "",
                  "SOURCE_BOUND",
                )
              )
            else
              pc.scalaConstructorEvidence(
                CompilerVirtualFileParams(
                  source.toURI,
                  text,
                  token = cancelToken,
                )
              ).asScala
          case None =>
            Future.successful(
              scala.meta.pc.ScalaConstructorEvidence.unavailable(
                source.toURI.toString,
                "",
                "BUILD_COMPILER_UNAVAILABLE",
              )
            )
        }
      })
    }
  }

  /**
   * Bounded demand-driven callsite selection evidence (codehop.metals-callsite-selection.v1).
   * Dispatches strictly to the owning build target:
   * - Scala 3 targets: compiled `.tasty` products via `Scala3TastySelectionProvider`
   * - Scala 2 targets: target-scoped `ScalaPresentationCompiler` (no fallback compiler)
   */
  def scalaCallsiteSelectionEvidence(
      params: ScalaCallsiteSelectionParams,
      cancelToken: CancelToken,
  ): Future[ScalaCallsiteSelectionResult] = {
    ScalaCallsiteSelectionEvidence.validate(params) match {
      case Left(reason) =>
        return Future.successful(
          ScalaCallsiteSelectionEvidence.invalidRequest(params, reason)
        )
      case Right(limits) =>
        val targetId = new BuildTargetIdentifier(params.buildTargetId)
        buildTargets.scalaTarget(targetId) match {
          case None =>
            Future.successful(
              ScalaCallsiteSelectionEvidence.failure(
                buildTargetId = params.buildTargetId,
                scalaVersion = "",
                platform = "jvm",
                producerKind =
                  ScalaCallsiteSelectionEvidence.ProducerUnavailable,
                status = "TARGET_UNAVAILABLE",
                reason = "BUILD_TARGET_NOT_FOUND",
              )
            )
          case Some(scalaTarget) =>
            val scalaVersion = scalaTarget.scalaVersion
            val platform = ScalaCallsiteSelectionEvidence.platformName(
              scalaTarget.scalaPlatform
            )
            val isScala3 = ScalaVersions.isScala3Version(scalaVersion)
            val isScala2 = scalaVersion.startsWith("2.")
            if (!isScala3 && !isScala2) {
              return Future.successful(
                ScalaCallsiteSelectionEvidence.failure(
                  buildTargetId = params.buildTargetId,
                  scalaVersion = scalaVersion,
                  platform = platform,
                  producerKind =
                    ScalaCallsiteSelectionEvidence.ProducerUnavailable,
                  status = "UNSUPPORTED_COMPILER_VERSION",
                  reason = s"UNSUPPORTED_SCALA_VERSION:$scalaVersion",
                )
              )
            }

            val producerKind =
              if (isScala3)
                ScalaCallsiteSelectionEvidence.ProducerCompiledTypedTree
              else
                ScalaCallsiteSelectionEvidence.ProducerPresentationCompiler

            val docRequests = params.documents.asScala.toSeq
            val deadlineNanos =
              System.nanoTime() + limits.timeoutMs.toLong * 1000000L

            // Verify target membership and on-disk frozen source digests upfront.
            sealed trait VerifiedDoc
            final case class ReadyDoc(
                req: ScalaCallsiteSelectionDocumentRequest,
                path: AbsolutePath,
                text: String,
                md5: String,
                sha256: String,
            ) extends VerifiedDoc
            final case class FailedDoc(
                result: ScalaCallsiteSelectionDocumentResult
            ) extends VerifiedDoc

            val checkedDocs: Seq[VerifiedDoc] = docRequests.map { docReq =>
              val path = docReq.uri.toAbsolutePath
              if (!buildTargets.inverseSourcesAll(path).contains(targetId)) {
                FailedDoc(
                  ScalaCallsiteSelectionEvidence.unavailableDocument(
                    docReq,
                    "UNAVAILABLE",
                    "BUILD_TARGET_MISMATCH",
                  )
                )
              } else if (!path.isFile) {
                FailedDoc(
                  ScalaCallsiteSelectionEvidence.unavailableDocument(
                    docReq,
                    "UNAVAILABLE",
                    "SOURCE_UNAVAILABLE",
                  )
                )
              } else {
                val sizeTry = Try(java.nio.file.Files.size(path.toNIO))
                if (
                  sizeTry.isFailure || sizeTry.get > ScalaCallsiteSelectionEvidence.MaxSourceBytes
                ) {
                  FailedDoc(
                    ScalaCallsiteSelectionEvidence.unavailableDocument(
                      docReq,
                      "UNAVAILABLE",
                      "SOURCE_BOUND",
                    )
                  )
                } else {
                  Try(
                    java.nio.file.Files.readAllBytes(path.toNIO)
                  ).toOption match {
                    case None =>
                      FailedDoc(
                        ScalaCallsiteSelectionEvidence.unavailableDocument(
                          docReq,
                          "UNAVAILABLE",
                          "SOURCE_READ_ERROR",
                        )
                      )
                    case Some(bytes) =>
                      val actualMd5 =
                        ScalaCallsiteSelectionEvidence.md5Hex(bytes)
                      val actualSha256 =
                        ScalaCallsiteSelectionEvidence.sha256Prefixed(bytes)
                      val expectedSha =
                        ScalaCallsiteSelectionEvidence.normalizeSha256(
                          docReq.sourceSha256
                        )
                      if (
                        !docReq.md5.equalsIgnoreCase(actualMd5) ||
                        !expectedSha.contains(actualSha256)
                      ) {
                        FailedDoc(
                          ScalaCallsiteSelectionEvidence.unavailableDocument(
                            docReq,
                            "UNAVAILABLE",
                            "SOURCE_DIGEST_MISMATCH",
                            Some(actualMd5),
                            Some(actualSha256),
                          )
                        )
                      } else {
                        val text = new String(
                          bytes,
                          java.nio.charset.StandardCharsets.UTF_8,
                        )
                        ReadyDoc(docReq, path, text, actualMd5, actualSha256)
                      }
                  }
                }
              }
            }

            if (isScala3) {
              val cpFuture: Future[List[String]] =
                buildTargets
                  .targetClasspath(targetId, Promise[Unit]())
                  .getOrElse(
                    Future.successful(scalaTarget.classpath.getOrElse(Nil))
                  )
              cpFuture.flatMap { cpRaw =>
                cancelToken.checkCanceled()
                val rawClasspath =
                  Option(scalaTarget.scalac.getClasspath())
                    .map(_.asScala.toList)
                    .filter(_.nonEmpty)
                    .getOrElse(cpRaw)
                val classpathEntries = rawClasspath.map { entry =>
                  Scala3TastySelectionProvider
                    .resolveJarUriOrPath(entry)
                    .map(_.toAbsolutePath.normalize().toString)
                    .getOrElse(entry)
                }
                val compilerJars = Option(scalaTarget.scalaInfo.getJars())
                  .map(
                    _.asScala.toSeq.flatMap(
                      Scala3TastySelectionProvider.resolveJarUriOrPath
                    )
                  )
                  .getOrElse(Seq.empty)
                val outputRootOpt =
                  Option(scalaTarget.classDirectory)
                    .filter(_.nonEmpty)
                    .flatMap(d => Try(d.toAbsolutePath.toNIO).toOption)
                val targetBaseDir =
                  Option(scalaTarget.baseDirectory)
                    .filter(_.nonEmpty)
                    .flatMap(d => Try(d.toAbsolutePath.toNIO).toOption)

                val resultsArray =
                  new Array[ScalaCallsiteSelectionDocumentResult](
                    checkedDocs.size
                  )
                val readyEntries =
                  scala.collection.mutable.ArrayBuffer.empty[(Int, ReadyDoc)]
                checkedDocs.zipWithIndex.foreach {
                  case (FailedDoc(res), idx) =>
                    resultsArray(idx) = res
                  case (rd: ReadyDoc, idx) =>
                    readyEntries += ((idx, rd))
                }

                val docsFuture
                    : Future[Seq[ScalaCallsiteSelectionDocumentResult]] =
                  if (readyEntries.isEmpty) {
                    Future.successful(resultsArray.toSeq)
                  } else {
                    val remainingMs =
                      math.max(
                        0L,
                        (deadlineNanos - System.nanoTime()) / 1000000L,
                      )
                    if (remainingMs <= 0L) {
                      readyEntries.foreach { case (idx, rd) =>
                        resultsArray(idx) =
                          ScalaCallsiteSelectionEvidence.unavailableDocument(
                            rd.req,
                            "TIMEOUT",
                            "CALLSITE_SELECTION_TIMEOUT",
                            Some(rd.md5),
                            Some(rd.sha256),
                          )
                      }
                      Future.successful(resultsArray.toSeq)
                    } else {
                      outputRootOpt match {
                        case None =>
                          readyEntries.foreach { case (idx, rd) =>
                            resultsArray(idx) = ScalaCallsiteSelectionEvidence
                              .unavailableDocument(
                                rd.req,
                                "PRODUCT_ABSENT",
                                "OUTPUT_ROOT_UNAVAILABLE",
                                Some(rd.md5),
                                Some(rd.sha256),
                              )
                          }
                          Future.successful(resultsArray.toSeq)
                        case Some(outRoot) =>
                          val batchLimits = limits.copy(
                            timeoutMs = math
                              .min(
                                limits.timeoutMs.toLong,
                                remainingMs,
                              )
                              .toInt
                          )
                          val batchInputs = readyEntries.map { case (_, rd) =>
                            Scala3TastySelectionProvider.BatchDocumentInput(
                              docReq = rd.req,
                              docAbsPath = rd.path,
                              sourceText = rd.text,
                              verifiedMd5 = rd.md5,
                              verifiedSha256 = rd.sha256,
                            )
                          }.toSeq
                          scala3TastySelectionProvider
                            .inspectBatch(
                              docs = batchInputs,
                              buildTargetId = params.buildTargetId,
                              scalaVersion = scalaVersion,
                              platform = platform,
                              compilerJars = compilerJars,
                              classpathEntries = classpathEntries,
                              compilerOptions = scalaTarget.options,
                              outputRootPath = outRoot,
                              targetBaseDir = targetBaseDir,
                              limits = batchLimits,
                              cancelToken = cancelToken,
                            )
                            .map { batchResults =>
                              var j = 0
                              while (
                                j < readyEntries.size && j < batchResults.size
                              ) {
                                resultsArray(readyEntries(j)._1) =
                                  batchResults(j)
                                j += 1
                              }
                              while (j < readyEntries.size) {
                                val (origIdx, rd) = readyEntries(j)
                                resultsArray(origIdx) =
                                  ScalaCallsiteSelectionEvidence
                                    .unavailableDocument(
                                      rd.req,
                                      "UNAVAILABLE",
                                      "INCOMPLETE_BATCH_DOCUMENT_CENSUS",
                                      Some(rd.md5),
                                      Some(rd.sha256),
                                    )
                                j += 1
                              }
                              resultsArray.toSeq
                            }
                      }
                    }
                  }

                docsFuture.map { docs =>
                  cancelToken.checkCanceled()
                  ScalaCallsiteSelectionEvidence.bounded(
                    ScalaCallsiteSelectionResult(
                      format = ScalaCallsiteSelectionEvidence.FormatVersion,
                      buildTargetId = params.buildTargetId,
                      scalaVersion = scalaVersion,
                      platform = platform,
                      producerKind = producerKind,
                      status = "AVAILABLE",
                      reason = "",
                      documents = docs.asJava,
                    )
                  )
                }
              }
            } else {
              // Scala 2 dedicated batch-scoped PresentationCompiler (isolated from interactive jcache;
              // processes documents sequentially under the batch deadline and shuts down in finally).
              buildTargets.targetClasspath(targetId, Promise[Unit]()) match {
                case None =>
                  Future.successful(
                    ScalaCallsiteSelectionEvidence.failure(
                      buildTargetId = params.buildTargetId,
                      scalaVersion = scalaVersion,
                      platform = platform,
                      producerKind = producerKind,
                      status = "TARGET_UNAVAILABLE",
                      reason = "BUILD_TARGET_CLASSPATH_UNAVAILABLE",
                    )
                  )
                case Some(cpFuture) =>
                  cpFuture.flatMap { cpRaw =>
                    cancelToken.checkCanceled()
                    val hasReadyDoc =
                      checkedDocs.exists(_.isInstanceOf[ReadyDoc])
                    if (!hasReadyDoc) {
                      val docs = checkedDocs.collect { case FailedDoc(r) => r }
                      Future.successful(
                        ScalaCallsiteSelectionEvidence.bounded(
                          ScalaCallsiteSelectionResult(
                            format =
                              ScalaCallsiteSelectionEvidence.FormatVersion,
                            buildTargetId = params.buildTargetId,
                            scalaVersion = scalaVersion,
                            platform = platform,
                            producerKind = producerKind,
                            status = "AVAILABLE",
                            reason = "",
                            documents = docs.asJava,
                          )
                        )
                      )
                    } else {
                      val rawClasspath =
                        Option(scalaTarget.scalac.getClasspath())
                          .map(_.asScala.toList)
                          .filter(_.nonEmpty)
                          .getOrElse(cpRaw)
                      val classpathEntries = rawClasspath.map { entry =>
                        Scala3TastySelectionProvider
                          .resolveJarUriOrPath(entry)
                          .map(_.toAbsolutePath.normalize().toString)
                          .getOrElse(entry)
                      }
                      val wsRoot =
                        workspace.toNIO.toAbsolutePath.normalize().toString
                      val outRoot = Option(scalaTarget.classDirectory)
                        .filter(_.nonEmpty)
                        .flatMap(d =>
                          Try(
                            d.toAbsolutePath.toNIO.toAbsolutePath
                              .normalize()
                              .toString
                          ).toOption
                        )
                        .getOrElse("")
                      val workspaceClassDirs =
                        Scala3TastySelectionProvider.collectWorkspaceClassDirs(
                          outRoot,
                          classpathEntries,
                          wsRoot,
                        )

                      val dedicatedLazyOpt =
                        mtagsResolver.resolve(scalaVersion) match {
                          case Some(mtags) =>
                            Some(
                              workDoneProgress.trackBlocking(
                                s"${config.icons().sync}Loading presentation compiler"
                              ) {
                                ScalaLazyCompiler(
                                  scalaTarget,
                                  mtags,
                                  search,
                                  completionItemPriority(),
                                  serverConfig.compilers.sourcePathMode,
                                  stripFatalWarnings = true,
                                )
                              }
                            )
                          case None =>
                            scribe.warn(
                              s"unsupported Scala ${scalaTarget.scalaVersion}"
                            )
                            None
                        }

                      dedicatedLazyOpt match {
                        case None =>
                          Future.successful(
                            ScalaCallsiteSelectionEvidence.failure(
                              buildTargetId = params.buildTargetId,
                              scalaVersion = scalaVersion,
                              platform = platform,
                              producerKind = producerKind,
                              status = "TARGET_UNAVAILABLE",
                              reason = "BUILD_COMPILER_UNAVAILABLE",
                            )
                          )
                        case Some(lazyPc) =>
                          val initRemainingMs = math.max(
                            1L,
                            (deadlineNanos - System.nanoTime()) / 1000000L,
                          )
                          val initTimeout = scala.concurrent.duration.Duration(
                            math.min(
                              initRemainingMs,
                              scala.concurrent.duration
                                .Duration(
                                  config.initialConfig.compilers.timeoutDelay,
                                  config.initialConfig.compilers.timeoutUnit,
                                )
                                .toMillis,
                            ),
                            java.util.concurrent.TimeUnit.MILLISECONDS,
                          )
                          val pcOpt =
                            try
                              Option(
                                lazyPc.awaitBuildTargetCompiler(initTimeout)
                              )
                            catch {
                              case NonFatal(e) =>
                                lazyPc.shutdown()
                                scribe.warn(
                                  s"Dedicated Scala 2 callsite PC failed to initialize for ${params.buildTargetId}",
                                  e,
                                )
                                None
                            }

                          pcOpt match {
                            case None =>
                              lazyPc.shutdown()
                              Future.successful(
                                ScalaCallsiteSelectionEvidence.failure(
                                  buildTargetId = params.buildTargetId,
                                  scalaVersion = scalaVersion,
                                  platform = platform,
                                  producerKind = producerKind,
                                  status = "TARGET_UNAVAILABLE",
                                  reason = "BUILD_COMPILER_UNAVAILABLE",
                                )
                              )
                            case Some(pc) =>
                              val batchFuture = checkedDocs.foldLeft(
                                Future.successful(
                                  Vector.empty[
                                    ScalaCallsiteSelectionDocumentResult
                                  ]
                                )
                              ) { (accFuture, item) =>
                                accFuture.flatMap { acc =>
                                  item match {
                                    case FailedDoc(res) =>
                                      Future.successful(acc :+ res)
                                    case ReadyDoc(
                                          req,
                                          path,
                                          text,
                                          md5,
                                          sha256,
                                        ) =>
                                      val remainingMs =
                                        (deadlineNanos - System
                                          .nanoTime()) / 1000000L
                                      if (remainingMs <= 0L) {
                                        Future.successful(
                                          acc :+ ScalaCallsiteSelectionEvidence
                                            .unavailableDocument(
                                              req,
                                              "TIMEOUT",
                                              "CALLSITE_SELECTION_TIMEOUT",
                                              Some(md5),
                                              Some(sha256),
                                            )
                                        )
                                      } else {
                                        val timeoutCancel =
                                          new java.util.concurrent.CompletableFuture[
                                            java.lang.Boolean
                                          ]()
                                        cancelToken.onCancel().thenAccept {
                                          canceled =>
                                            if (
                                              canceled == java.lang.Boolean.TRUE
                                            )
                                              timeoutCancel.complete(
                                                java.lang.Boolean.TRUE
                                              )
                                        }
                                        val timer = sh.schedule(
                                          new Runnable {
                                            override def run(): Unit = {
                                              timeoutCancel.complete(
                                                java.lang.Boolean.TRUE
                                              )
                                            }
                                          },
                                          remainingMs,
                                          java.util.concurrent.TimeUnit.MILLISECONDS,
                                        )
                                        val boundedToken = new CancelToken {
                                          override def onCancel()
                                              : java.util.concurrent.CompletionStage[
                                                java.lang.Boolean
                                              ] = timeoutCancel
                                          override def checkCanceled(): Unit = {
                                            cancelToken.checkCanceled()
                                            if (
                                              timeoutCancel.isDone &&
                                              timeoutCancel.getNow(
                                                java.lang.Boolean.FALSE
                                              ) == java.lang.Boolean.TRUE
                                            ) {
                                              throw new java.util.concurrent.CancellationException(
                                                "CALLSITE_SELECTION_TIMEOUT"
                                              )
                                            }
                                          }
                                        }
                                        val pcFuture =
                                          pc.scalaCallsiteSelectionEvidenceJson(
                                            CompilerVirtualFileParams(
                                              path.toURI,
                                              text,
                                              token = boundedToken,
                                            ),
                                            req.positions,
                                          )
                                        pcFuture
                                          .orTimeout(
                                            remainingMs,
                                            java.util.concurrent.TimeUnit.MILLISECONDS,
                                          )
                                          .asScala
                                          .map { json =>
                                            timer.cancel(false)
                                            acc :+ ScalaCallsiteSelectionEvidence
                                              .parseDocumentPayloadJson(
                                                json = json,
                                                docReq = req,
                                                verifiedMd5 = md5,
                                                verifiedSha256 = sha256,
                                                compilerProduct = null,
                                                workspaceRoot = Some(wsRoot),
                                                workspaceClassDirs =
                                                  workspaceClassDirs,
                                                platform = platform,
                                              )
                                          }
                                          .recover {
                                            case _: java.util.concurrent.TimeoutException =>
                                              timer.cancel(false)
                                              timeoutCancel.complete(
                                                java.lang.Boolean.TRUE
                                              )
                                              acc :+ ScalaCallsiteSelectionEvidence
                                                .unavailableDocument(
                                                  req,
                                                  "TIMEOUT",
                                                  "CALLSITE_SELECTION_TIMEOUT",
                                                  Some(md5),
                                                  Some(sha256),
                                                )
                                            case _: java.util.concurrent.CancellationException
                                                if timeoutCancel.isDone =>
                                              timer.cancel(false)
                                              acc :+ ScalaCallsiteSelectionEvidence
                                                .unavailableDocument(
                                                  req,
                                                  "TIMEOUT",
                                                  "CALLSITE_SELECTION_TIMEOUT",
                                                  Some(md5),
                                                  Some(sha256),
                                                )
                                            case NonFatal(e) =>
                                              timer.cancel(false)
                                              scribe.warn(
                                                s"Scala 2 callsite selection failed for ${req.uri}",
                                                e,
                                              )
                                              acc :+ ScalaCallsiteSelectionEvidence
                                                .unavailableDocument(
                                                  req,
                                                  "UNAVAILABLE",
                                                  s"PC_ERROR:${e.getClass.getSimpleName}",
                                                  Some(md5),
                                                  Some(sha256),
                                                )
                                          }
                                      }
                                  }
                                }
                              }

                              batchFuture
                                .andThen { case _ =>
                                  Try(pc.shutdown())
                                  Try(lazyPc.shutdown())
                                }
                                .map { docs =>
                                  cancelToken.checkCanceled()
                                  ScalaCallsiteSelectionEvidence.bounded(
                                    ScalaCallsiteSelectionResult(
                                      format =
                                        ScalaCallsiteSelectionEvidence.FormatVersion,
                                      buildTargetId = params.buildTargetId,
                                      scalaVersion = scalaVersion,
                                      platform = platform,
                                      producerKind = producerKind,
                                      status = "AVAILABLE",
                                      reason = "",
                                      documents = docs.asJava,
                                    )
                                  )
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

  def semanticdbTextDocument(
      source: AbsolutePath,
      text: String,
  ): s.TextDocument = {
    val pc = loadCompiler(source).getOrElse(fallbackCompiler(source))

    val (input, _, adjust) = sourceMapper.pcMapping(source, pc.scalaVersion())

    // NOTE(olafur): it's unfortunate that we block on `semanticdbTextDocument`
    // here but to avoid it we would need to refactor the `Semanticdbs` trait,
    // which requires more effort than it's worth.
    val params = new CompilerVirtualFileParams(
      source.toURI,
      input.value,
      token = EmptyCancelToken,
      outlineFiles = outlineFilesProvider.getOutlineFiles(pc.buildTargetId()),
    )
    val bytes = pc
      .semanticdbTextDocument(params)
      .get(
        config.initialConfig.compilers.timeoutDelay,
        config.initialConfig.compilers.timeoutUnit,
      )

    val textDocument = {
      val doc = s.TextDocument.parseFrom(bytes)
      if (doc.text.isEmpty()) doc.withText(text)
      else doc
    }
    adjust.adjustTextDocument(
      textDocument,
      text,
    )
  }

}

object Compilers {

  private sealed trait DefinitionMode
  private object DefinitionMode {
    case object Definition extends DefinitionMode
    case object Declaration extends DefinitionMode
    case object TypeDefinition extends DefinitionMode
  }

  sealed trait PresentationCompilerKey
  object PresentationCompilerKey {
    final case class ScalaBuildTarget(id: BuildTargetIdentifier)
        extends PresentationCompilerKey
    final case class JavaBuildTarget(id: BuildTargetIdentifier)
        extends PresentationCompilerKey
    final case class Default(language: s.Language)
        extends PresentationCompilerKey
    final case class ScalaFallback(scalaBinaryVersion: String)
        extends PresentationCompilerKey
  }
}
