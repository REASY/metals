package scala.meta.internal.metals

import java.util as ju

import ch.epfl.scala.bsp4j.BuildTargetIdentifier
import org.eclipse.lsp4j.Location

case class ImplementationWithStatusResult(
    format: String,
    locations: ju.List[Location],
    isIncomplete: Boolean,
    attemptedDocuments: Int,
    completedDocuments: Int,
    omittedDocuments: Int,
    depthLimitReached: Boolean,
    compilerQuarantined: Boolean,
    omissionReasons: ju.List[String],
)

case class CompileTargetsWithStatusParams(
    targets: ju.List[BuildTargetIdentifier],
    maxTargets: Int,
    timeoutMillis: Long,
    includeDependencies: Boolean = false,
)

case class CompileTargetWithStatus(
    uri: String,
    serverName: String,
    serverVersion: String,
    realCompilation: Boolean,
    statusCode: Int,
    reason: String,
    evidence: CompileTargetEvidence = null,
)

case class CompileTargetEvidence(
    requested: Boolean,
    dependencies: ju.List[String],
    output: CompileTargetOutput,
)

// Output locations belong to this BSP client. Presence alone never proves
// that a particular file was compiled or a SemanticDB document is fresh.
case class CompileTargetOutput(
    classDirectory: String,
    classDirectoryPresent: Boolean,
    semanticdbRoot: String,
    semanticdbDirectoryPresent: Boolean,
    scalaVersion: String,
)

case class CompileTargetsWithStatusResult(
    format: String,
    targets: ju.List[CompileTargetWithStatus],
    isIncomplete: Boolean,
)
