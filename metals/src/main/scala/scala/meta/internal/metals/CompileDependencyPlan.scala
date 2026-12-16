package scala.meta.internal.metals

import java.nio.file.Files
import java.nio.file.Path

import scala.collection.mutable
import scala.util.Try

import scala.meta.internal.metals.MetalsEnrichments.*
import scala.meta.io.AbsolutePath

import ch.epfl.scala.bsp4j.BuildTargetIdentifier

private[metals] final class CompileDependencyPlan private (
    val order: List[BuildTargetIdentifier],
    val dependencies: Map[BuildTargetIdentifier, List[BuildTargetIdentifier]],
    requested: Set[BuildTargetIdentifier],
) {
  def evidence(
      target: BuildTargetIdentifier,
      success: Boolean,
      folder: AbsolutePath,
      targets: BuildTargets,
  ): CompileTargetEvidence = {
    def directory(path: Path): Boolean =
      Try {
        path.startsWith(folder.toNIO) &&
        path.normalize == path &&
        Files.isDirectory(path) &&
        path.toRealPath() == path
      }.getOrElse(false)

    val output =
      if (!success) None
      else {
        val scala = targets.scalaTarget(target)
        val jvm: Option[JvmTarget] = scala.orElse(targets.javaTarget(target))
        jvm.map { owner =>
          val classes = owner.classDirectory.toAbsolutePath.toNIO
          val root = owner.getTargetroot.map(_.toNIO)
          CompileTargetOutput(
            classes.toUri.toASCIIString,
            directory(classes),
            root.map(_.toUri.toASCIIString).orNull,
            root.exists(p => directory(p.resolve("META-INF/semanticdb"))),
            scala.map(_.scalaVersion).orNull,
          )
        }
      }
    CompileTargetEvidence(
      requested(target),
      dependencies(target).map(_.getUri).asJava,
      output.orNull,
    )
  }
}

private[metals] object CompileDependencyPlan {
  def apply(
      requested: List[BuildTargetIdentifier],
      limit: Int,
      targets: BuildTargets,
  ): CompileDependencyPlan = {
    val pending = mutable.Queue.from(requested)
    val edges =
      mutable.Map.empty[BuildTargetIdentifier, List[BuildTargetIdentifier]]
    val tests = mutable.Set.empty[BuildTargetIdentifier]
    while (pending.nonEmpty) {
      val id = pending.dequeue()
      if (!edges.contains(id)) {
        require(edges.size < limit, "TARGET_BUDGET_OMITTED")
        val info = targets
          .info(id)
          .getOrElse(throw new IllegalArgumentException("TARGET_UNAVAILABLE"))
        require(info.getId == id, "TARGET_ID_MISMATCH")
        val deps = info.getDependencies.asScala.toList.distinct.sortBy(_.getUri)
        if (info.getTags.contains("test")) tests += id
        edges(id) = deps
        pending ++= deps
      }
    }
    // Kahn's algorithm with a stable URI tie-break and production priority.
    val dependents =
      mutable.Map.empty[BuildTargetIdentifier, List[BuildTargetIdentifier]]
    val remaining = mutable.Map.empty[BuildTargetIdentifier, Int]
    val ready = mutable.PriorityQueue.empty[BuildTargetIdentifier](using
      Ordering
        .by[BuildTargetIdentifier, (Boolean, String)](id =>
          (tests(id), id.getUri)
        )
        .reverse
    )
    edges.foreach { case (id, deps) =>
      remaining(id) = deps.size
      if (deps.isEmpty) ready.enqueue(id)
      deps.foreach { dep =>
        dependents(dep) = id :: dependents.getOrElse(dep, Nil)
      }
    }
    val ordered = List.newBuilder[BuildTargetIdentifier]
    while (ready.nonEmpty) {
      val id = ready.dequeue()
      ordered += id
      dependents.getOrElse(id, Nil).foreach { next =>
        remaining(next) -= 1
        if (remaining(next) == 0) ready.enqueue(next)
      }
    }
    val order = ordered.result()
    require(order.length == edges.size, "CYCLIC_TARGET_GRAPH")
    new CompileDependencyPlan(order, edges.toMap, requested.toSet)
  }
}
