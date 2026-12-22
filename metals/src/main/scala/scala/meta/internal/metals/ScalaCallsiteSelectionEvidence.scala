package scala.meta.internal.metals

import java.net.URI
import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util as ju

import scala.jdk.CollectionConverters.*
import scala.util.Try

import ch.epfl.scala.bsp4j.ScalaPlatform
import com.google.gson.Gson
import com.google.gson.JsonArray
import com.google.gson.JsonElement
import com.google.gson.JsonObject
import com.google.gson.JsonParser
import org.eclipse.lsp4j as l

case class ScalaCallsiteSelectionLimits(
    maxPositionsTotal: Integer,
    maxProducts: Integer,
    timeoutMs: Integer,
)

case class ScalaCallsiteSelectionDocumentRequest(
    uri: String,
    md5: String,
    sourceSha256: String,
    positions: ju.List[l.Position],
)

case class ScalaCallsiteSelectionParams(
    format: String,
    buildTargetId: String,
    documents: ju.List[ScalaCallsiteSelectionDocumentRequest],
    limits: ScalaCallsiteSelectionLimits,
)

case class ScalaCallsiteSelectionCompilerProduct(
    buildTargetId: String,
    compilerVersion: String,
    sourceSha256: String,
    outputRoot: String,
    productPaths: ju.List[String],
    productSha256s: ju.Map[String, String],
    classpathHash: String,
    compilerOptionsHash: String,
)

case class ScalaCallsiteCallableOrigin(
    kind: String,
    containerPath: String,
    entryPath: String,
    jdkModule: String,
)

case class ScalaCallsiteReceiverEvidence(
    ownerSymbol: String,
    binaryOwner: String,
    relationshipKind: String,
    supertypeChain: ju.List[String],
)

case class ScalaCallsiteSelectedCallable(
    semanticdbSymbol: String,
    ownerSymbol: String,
    binaryOwner: String,
    memberName: String,
    erasedJvmDescriptor: String,
    isConstructor: Boolean,
    isSyntheticApply: Boolean,
    isAbstract: Boolean,
    isFinal: Boolean,
    isStatic: Boolean,
    isPrivate: Boolean,
    isPrivateThis: Boolean,
    isDefaultMethod: Boolean,
    isNative: Boolean,
    isSynthetic: Boolean,
    isMacro: Boolean,
    isInline: Boolean,
    isTransparent: Boolean,
    isOwnerInterface: Boolean,
    isOwnerFinal: Boolean,
    isOwnerObject: Boolean,
    isJavaDefined: Boolean,
    origin: ScalaCallsiteCallableOrigin,
    receiver: ScalaCallsiteReceiverEvidence,
)

case class ScalaCallsiteSelectionPositionResult(
    requestPosition: l.Position,
    status: String,
    reason: String,
    tokenRange: l.Range,
    expressionRange: l.Range,
    selectedCallable: ScalaCallsiteSelectedCallable,
)

case class ScalaCallsiteSelectionDocumentResult(
    uri: String,
    md5: String,
    sourceSha256: String,
    status: String,
    reason: String,
    compilerProduct: ScalaCallsiteSelectionCompilerProduct,
    results: ju.List[ScalaCallsiteSelectionPositionResult],
)

case class ScalaCallsiteSelectionResult(
    format: String,
    buildTargetId: String,
    scalaVersion: String,
    platform: String,
    producerKind: String,
    status: String,
    reason: String,
    documents: ju.List[ScalaCallsiteSelectionDocumentResult],
)

object ScalaCallsiteSelectionEvidence {
  val FormatVersion = "codehop.metals-callsite-selection.v1"
  val MaxDocuments = 32
  val MaxPositionsTotalCap = 2048
  val DefaultMaxPositionsTotal = 2048
  val MaxProductsCap = 64
  val DefaultMaxProducts = 64
  val MaxTimeoutMsCap = 60000
  val DefaultTimeoutMs = 30000
  val MaxSourceBytes: Int = 4 * 1024 * 1024
  val MaxResponseBytes: Int = 8 * 1024 * 1024

  val ProducerCompiledTypedTree = "COMPILED_TYPED_TREE"
  val ProducerPresentationCompiler = "PRESENTATION_COMPILER_TYPED_TREE"
  val ProducerUnavailable = "UNAVAILABLE"

  final case class EffectiveLimits(
      maxPositionsTotal: Int,
      maxProducts: Int,
      timeoutMs: Int,
  )

  def effectiveLimits(limits: ScalaCallsiteSelectionLimits): EffectiveLimits = {
    def clamp(raw: Integer, defaultVal: Int, maxVal: Int): Int =
      if (raw == null || raw.intValue() <= 0) defaultVal
      else math.min(raw.intValue(), maxVal)

    if (limits == null)
      EffectiveLimits(
        DefaultMaxPositionsTotal,
        DefaultMaxProducts,
        DefaultTimeoutMs,
      )
    else
      EffectiveLimits(
        clamp(
          limits.maxPositionsTotal,
          DefaultMaxPositionsTotal,
          MaxPositionsTotalCap,
        ),
        clamp(limits.maxProducts, DefaultMaxProducts, MaxProductsCap),
        clamp(limits.timeoutMs, DefaultTimeoutMs, MaxTimeoutMsCap),
      )
  }

  def platformName(platform: ScalaPlatform): String =
    platform match {
      case ScalaPlatform.JS => "js"
      case ScalaPlatform.NATIVE => "native"
      case _ => "jvm"
    }

  def normalizeSha256(raw: String): Option[String] =
    if (raw == null) None
    else if (raw.matches("sha256:[0-9a-fA-F]{64}"))
      Some("sha256:" + raw.substring(7).toLowerCase(ju.Locale.ROOT))
    else if (raw.matches("[0-9a-fA-F]{64}"))
      Some("sha256:" + raw.toLowerCase(ju.Locale.ROOT))
    else None

  def sha256Prefixed(bytes: Array[Byte]): String = {
    val digest = MessageDigest.getInstance("SHA-256").digest(bytes)
    val sb = new java.lang.StringBuilder(7 + digest.length * 2)
    sb.append("sha256:")
    var i = 0
    while (i < digest.length) {
      val v = digest(i) & 0xff
      val hi = Character.forDigit(v >>> 4, 16)
      val lo = Character.forDigit(v & 0x0f, 16)
      sb.append(hi).append(lo)
      i += 1
    }
    sb.toString
  }

  private val BloopClientClassesRegex =
    """/bloop-bsp-clients-classes/(classes|test-classes)-[^/]+$""".r

  def normalizeClasspathEntryForHash(entry: String): String = {
    if (entry == null) ""
    else {
      val norm = entry.replace('\\', '/').stripSuffix("/")
      BloopClientClassesRegex.replaceFirstIn(
        norm,
        "/bloop-bsp-clients-classes/$1",
      )
    }
  }

  def isMetalsInjectedSemanticdbPluginJar(entry: String): Boolean = {
    if (entry == null) false
    else {
      val norm = entry.replace('\\', '/')
      val fileName = norm.substring(norm.lastIndexOf('/') + 1)
      (fileName.startsWith("semanticdb-javac-") && fileName.endsWith(".jar") &&
        (norm.contains("/bloop/semanticdb/com.sourcegraph.semanticdb-javac.") ||
          norm.contains("/com/sourcegraph/semanticdb-javac/"))) ||
      (fileName.startsWith("semanticdb-scalac_") && fileName.endsWith(".jar") &&
        (norm.contains("/bloop/semanticdb/") || norm.contains(
          "/org/scalameta/semanticdb-scalac_"
        )))
    }
  }

  def normalizeCompilerOptionsForHash(options: Seq[String]): Seq[String] = {
    val out = scala.collection.mutable.ListBuffer.empty[String]
    val arr = options.toIndexedSeq
    var i = 0
    while (i < arr.length) {
      val opt = arr(i)
      if (opt == "-Xsemanticdb" || opt == "-Yrangepos") {
        i += 1
      } else if (opt == "-sourceroot" || opt == "-semanticdb-target") {
        i += 2
      } else if (
        opt.startsWith("-sourceroot:") ||
        opt.startsWith("-semanticdb-target:") ||
        opt.startsWith("-P:semanticdb:") ||
        (opt.startsWith("-Xplugin:") && opt.contains("semanticdb-scalac"))
      ) {
        i += 1
      } else {
        out += opt
        i += 1
      }
    }
    out.toList
  }

  def hashStringList(values: Seq[String]): String = {
    val arr = new JsonArray()
    values.foreach(arr.add)
    sha256Prefixed(arr.toString.getBytes(StandardCharsets.UTF_8))
  }

  def hashClasspathEntries(entries: Seq[String]): String =
    hashStringList(
      entries
        .map(normalizeClasspathEntryForHash)
        .filterNot(isMetalsInjectedSemanticdbPluginJar)
    )

  def hashCompilerOptions(options: Seq[String]): String =
    hashStringList(normalizeCompilerOptionsForHash(options))

  def md5Hex(bytes: Array[Byte]): String = {
    val digest = MessageDigest.getInstance("MD5").digest(bytes)
    val sb = new java.lang.StringBuilder(digest.length * 2)
    var i = 0
    while (i < digest.length) {
      val v = digest(i) & 0xff
      sb.append(Character.forDigit(v >>> 4, 16))
      sb.append(Character.forDigit(v & 0x0f, 16))
      i += 1
    }
    sb.toString
  }

  def validate(
      params: ScalaCallsiteSelectionParams
  ): Either[String, EffectiveLimits] = {
    if (params == null) return Left("NULL_PARAMS")
    if (params.format != FormatVersion) return Left("UNSUPPORTED_FORMAT")
    if (
      params.buildTargetId == null || params.buildTargetId.isEmpty ||
      params.buildTargetId.length > 8192
    ) return Left("INVALID_BUILD_TARGET_ID")
    if (
      params.documents == null || params.documents.isEmpty ||
      params.documents.size > MaxDocuments
    ) return Left("INVALID_DOCUMENTS_COUNT")

    val limits = effectiveLimits(params.limits)
    val docs = params.documents.asScala.toIndexedSeq
    val seenUris = new ju.HashSet[String]()
    var totalPositions = 0
    var i = 0
    while (i < docs.length) {
      val doc = docs(i)
      if (doc == null) return Left("NULL_DOCUMENT")
      if (!isValidFileUri(doc.uri)) return Left("INVALID_DOCUMENT_URI")
      if (!seenUris.add(doc.uri)) return Left("DUPLICATE_DOCUMENT_URI")
      if (doc.md5 == null || !doc.md5.matches("[0-9a-fA-F]{32}"))
        return Left("INVALID_DOCUMENT_MD5")
      if (normalizeSha256(doc.sourceSha256).isEmpty)
        return Left("INVALID_DOCUMENT_SHA256")
      if (doc.positions == null) return Left("NULL_POSITIONS")
      val posList = doc.positions.asScala.toIndexedSeq
      totalPositions += posList.size
      if (totalPositions > limits.maxPositionsTotal)
        return Left("POSITIONS_LIMIT_EXCEEDED")
      var j = 0
      while (j < posList.length) {
        val pos = posList(j)
        if (pos == null || pos.getLine < 0 || pos.getCharacter < 0)
          return Left("INVALID_POSITION")
        j += 1
      }
      i += 1
    }

    Right(limits)
  }

  private def isValidFileUri(uri: String): Boolean =
    uri != null && uri.length <= 8192 && Try {
      val parsed = new URI(uri)
      parsed.getScheme == "file" &&
      parsed.getRawQuery == null &&
      parsed.getRawFragment == null &&
      parsed.getPath != null &&
      parsed.getPath.startsWith("/") &&
      (parsed.getAuthority == null || parsed.getAuthority.isEmpty)
    }.getOrElse(false)

  def failure(
      buildTargetId: String,
      scalaVersion: String,
      platform: String,
      producerKind: String,
      status: String,
      reason: String,
  ): ScalaCallsiteSelectionResult =
    ScalaCallsiteSelectionResult(
      format = FormatVersion,
      buildTargetId = Option(buildTargetId).getOrElse(""),
      scalaVersion = Option(scalaVersion).getOrElse(""),
      platform = Option(platform).getOrElse("jvm"),
      producerKind = producerKind,
      status = status,
      reason = reason,
      documents = ju.Collections.emptyList(),
    )

  def invalidRequest(
      params: ScalaCallsiteSelectionParams,
      reason: String,
  ): ScalaCallsiteSelectionResult =
    failure(
      buildTargetId = if (params != null) params.buildTargetId else "",
      scalaVersion = "",
      platform = "jvm",
      producerKind = ProducerUnavailable,
      status = "INVALID_REQUEST",
      reason = reason,
    )

  def unavailableDocument(
      doc: ScalaCallsiteSelectionDocumentRequest,
      status: String,
      reason: String,
      actualMd5: Option[String] = None,
      actualSha256: Option[String] = None,
  ): ScalaCallsiteSelectionDocumentResult =
    ScalaCallsiteSelectionDocumentResult(
      uri = doc.uri,
      md5 = actualMd5.getOrElse(doc.md5),
      sourceSha256 = actualSha256.getOrElse(
        normalizeSha256(doc.sourceSha256).getOrElse(doc.sourceSha256)
      ),
      status = status,
      reason = reason,
      compilerProduct = null,
      results = ju.Collections.emptyList(),
    )

  def bounded(
      result: ScalaCallsiteSelectionResult
  ): ScalaCallsiteSelectionResult =
    if (
      new Gson()
        .toJson(result)
        .getBytes(StandardCharsets.UTF_8)
        .length > MaxResponseBytes
    )
      failure(
        buildTargetId = result.buildTargetId,
        scalaVersion = result.scalaVersion,
        platform = result.platform,
        producerKind = result.producerKind,
        status = "UNAVAILABLE",
        reason = "RESPONSE_BOUND",
      )
    else result

  /**
   * Parse the JSON document payload returned by either Producer A (Scala 2 PC)
   * or Producer B (Scala 3 TASTy bridge) into a validated document result
   * guaranteeing a strict 1-to-1 position census.
   */
  def parseDocumentPayloadJson(
      json: String,
      docReq: ScalaCallsiteSelectionDocumentRequest,
      verifiedMd5: String,
      verifiedSha256: String,
      compilerProduct: ScalaCallsiteSelectionCompilerProduct,
      workspaceRoot: Option[String],
      workspaceClassDirs: Seq[String],
      platform: String,
  ): ScalaCallsiteSelectionDocumentResult = {
    if (json == null || json.isEmpty) {
      return unavailableDocument(
        docReq,
        "UNAVAILABLE",
        "EMPTY_PRODUCER_PAYLOAD",
        Some(verifiedMd5),
        Some(verifiedSha256),
      )
    }
    Try(JsonParser.parseString(json).getAsJsonObject).toOption match {
      case None =>
        unavailableDocument(
          docReq,
          "UNAVAILABLE",
          "MALFORMED_PRODUCER_PAYLOAD",
          Some(verifiedMd5),
          Some(verifiedSha256),
        )
      case Some(obj) =>
        val status = optString(obj, "status").getOrElse("UNAVAILABLE")
        val reason = optString(obj, "reason").orNull
        if (status != "AVAILABLE") {
          ScalaCallsiteSelectionDocumentResult(
            uri = docReq.uri,
            md5 = verifiedMd5,
            sourceSha256 = verifiedSha256,
            status = status,
            reason = reason,
            compilerProduct = null,
            results = ju.Collections.emptyList(),
          )
        } else {
          val rawResults =
            if (obj.has("results") && obj.get("results").isJsonArray)
              obj.getAsJsonArray("results").asScala.toSeq
            else Seq.empty
          val expectedPositions = docReq.positions.asScala.toSeq
          if (rawResults.size != expectedPositions.size) {
            unavailableDocument(
              docReq,
              "UNAVAILABLE",
              "INCOMPLETE_POSITION_CENSUS",
              Some(verifiedMd5),
              Some(verifiedSha256),
            )
          } else {
            val parsed = new ju.ArrayList[ScalaCallsiteSelectionPositionResult](
              rawResults.size
            )
            var mismatch = false
            var i = 0
            while (i < rawResults.size && !mismatch) {
              val item = rawResults(i)
              if (!item.isJsonObject) {
                mismatch = true
              } else {
                val posRes = parsePositionResult(
                  item.getAsJsonObject,
                  workspaceRoot,
                  workspaceClassDirs,
                  platform,
                )
                val expected = expectedPositions(i)
                if (
                  posRes.requestPosition == null ||
                  posRes.requestPosition.getLine != expected.getLine ||
                  posRes.requestPosition.getCharacter != expected.getCharacter
                ) {
                  mismatch = true
                } else {
                  parsed.add(posRes)
                }
              }
              i += 1
            }
            if (mismatch) {
              unavailableDocument(
                docReq,
                "UNAVAILABLE",
                "POSITION_CENSUS_MISMATCH",
                Some(verifiedMd5),
                Some(verifiedSha256),
              )
            } else {
              ScalaCallsiteSelectionDocumentResult(
                uri = docReq.uri,
                md5 = verifiedMd5,
                sourceSha256 = verifiedSha256,
                status = "AVAILABLE",
                reason = null,
                compilerProduct = compilerProduct,
                results = parsed,
              )
            }
          }
        }
    }
  }

  private def parsePositionResult(
      obj: JsonObject,
      workspaceRoot: Option[String],
      workspaceClassDirs: Seq[String],
      platform: String,
  ): ScalaCallsiteSelectionPositionResult = {
    val reqPos = optObject(obj, "requestPosition").map(parsePosition).orNull
    val status = optString(obj, "status").getOrElse("UNAVAILABLE")
    val reason = optString(obj, "reason").orNull
    val tokenRange = optObject(obj, "tokenRange").map(parseRange).orNull
    val exprRange = optObject(obj, "expressionRange").map(parseRange).orNull
    val selected =
      optObject(obj, "selectedCallable")
        .map(
          parseSelectedCallable(_, workspaceRoot, workspaceClassDirs, platform)
        )
        .orNull
    ScalaCallsiteSelectionPositionResult(
      requestPosition = reqPos,
      status = status,
      reason = reason,
      tokenRange = tokenRange,
      expressionRange = exprRange,
      selectedCallable = selected,
    )
  }

  private def parseSelectedCallable(
      obj: JsonObject,
      workspaceRoot: Option[String],
      workspaceClassDirs: Seq[String],
      platform: String,
  ): ScalaCallsiteSelectedCallable = {
    val originObj = optObject(obj, "origin")
    val origin = originObj
      .map(parseOrigin(_, workspaceRoot, workspaceClassDirs, platform))
      .getOrElse(ScalaCallsiteCallableOrigin("UNKNOWN", null, null, null))
    val receiver = optObject(obj, "receiver").map(parseReceiver).orNull
    ScalaCallsiteSelectedCallable(
      semanticdbSymbol = optString(obj, "semanticdbSymbol").getOrElse(""),
      ownerSymbol = optString(obj, "ownerSymbol").getOrElse(""),
      binaryOwner = optString(obj, "binaryOwner").orNull,
      memberName = optString(obj, "memberName").getOrElse(""),
      erasedJvmDescriptor = optString(obj, "erasedJvmDescriptor").orNull,
      isConstructor = optBool(obj, "isConstructor"),
      isSyntheticApply = optBool(obj, "isSyntheticApply"),
      isAbstract = optBool(obj, "isAbstract"),
      isFinal = optBool(obj, "isFinal"),
      isStatic = optBool(obj, "isStatic"),
      isPrivate = optBool(obj, "isPrivate"),
      isPrivateThis = optBool(obj, "isPrivateThis"),
      isDefaultMethod = optBool(obj, "isDefaultMethod"),
      isNative = optBool(obj, "isNative"),
      isSynthetic = optBool(obj, "isSynthetic"),
      isMacro = optBool(obj, "isMacro"),
      isInline = optBool(obj, "isInline"),
      isTransparent = optBool(obj, "isTransparent"),
      isOwnerInterface = optBool(obj, "isOwnerInterface"),
      isOwnerFinal = optBool(obj, "isOwnerFinal"),
      isOwnerObject = optBool(obj, "isOwnerObject"),
      isJavaDefined = optBool(obj, "isJavaDefined"),
      origin = origin,
      receiver = receiver,
    )
  }

  private def parseOrigin(
      obj: JsonObject,
      workspaceRoot: Option[String],
      workspaceClassDirs: Seq[String],
      platform: String,
  ): ScalaCallsiteCallableOrigin = {
    var kind = optString(obj, "kind").getOrElse("UNKNOWN")
    var container = optString(obj, "containerPath").orNull
    var entry = optString(obj, "entryPath").orNull
    val jdkMod = optString(obj, "jdkModule").orNull

    if (kind == "WORKSPACE_FILE" && entry != null) {
      workspaceRoot.foreach { ws =>
        val normWs = ws.replace('\\', '/').stripSuffix("/")
        val normEntry = entry.replace('\\', '/')
        if (normEntry.startsWith(normWs + "/")) {
          entry = normEntry.substring(normWs.length + 1)
        }
      }
    } else if (kind == "WORKSPACE_CLASS_DIR" && entry != null) {
      val normEntry = entry.replace('\\', '/')
      val matchingDir = workspaceClassDirs
        .map(_.replace('\\', '/').stripSuffix("/"))
        .filter(_.nonEmpty)
        .sortBy(-_.length)
        .find(dir => normEntry.startsWith(dir + "/"))
      matchingDir.foreach { dir =>
        if (container == null) container = dir
        entry = normEntry.substring(dir.length + 1)
      }
    } else if (
      platform == "js" && kind == "DEPENDENCY_JAR" && entry != null &&
      entry.endsWith(".sjsir")
    ) {
      kind = "SCALAJS_IR"
    }

    ScalaCallsiteCallableOrigin(kind, container, entry, jdkMod)
  }

  private def parseReceiver(obj: JsonObject): ScalaCallsiteReceiverEvidence = {
    val chain = new ju.ArrayList[String]()
    if (obj.has("supertypeChain") && obj.get("supertypeChain").isJsonArray) {
      obj.getAsJsonArray("supertypeChain").asScala.take(32).foreach { elem =>
        if (elem != null && !elem.isJsonNull) chain.add(elem.getAsString)
      }
    }
    ScalaCallsiteReceiverEvidence(
      ownerSymbol = optString(obj, "ownerSymbol").getOrElse(""),
      binaryOwner = optString(obj, "binaryOwner").orNull,
      relationshipKind =
        optString(obj, "relationshipKind").getOrElse("UNKNOWN"),
      supertypeChain = chain,
    )
  }

  private def parseRange(obj: JsonObject): l.Range =
    new l.Range(
      optObject(obj, "start")
        .map(parsePosition)
        .getOrElse(new l.Position(0, 0)),
      optObject(obj, "end").map(parsePosition).getOrElse(new l.Position(0, 0)),
    )

  private def parsePosition(obj: JsonObject): l.Position =
    new l.Position(
      optInt(obj, "line"),
      optInt(obj, "character"),
    )

  private def optString(obj: JsonObject, key: String): Option[String] =
    if (obj.has(key) && !obj.get(key).isJsonNull)
      Some(obj.get(key).getAsString)
    else None

  private def optBool(obj: JsonObject, key: String): Boolean =
    if (obj.has(key) && !obj.get(key).isJsonNull)
      obj.get(key).getAsBoolean
    else false

  private def optInt(obj: JsonObject, key: String): Int =
    if (obj.has(key) && !obj.get(key).isJsonNull)
      obj.get(key).getAsInt
    else 0

  private def optObject(obj: JsonObject, key: String): Option[JsonObject] = {
    val elem: JsonElement = obj.get(key)
    if (elem != null && elem.isJsonObject) Some(elem.getAsJsonObject)
    else None
  }
}
