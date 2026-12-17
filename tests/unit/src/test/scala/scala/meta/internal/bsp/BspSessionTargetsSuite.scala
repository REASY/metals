package scala.meta.internal.bsp

import java.util as ju

import scala.jdk.CollectionConverters.*

import scala.meta.internal.metals.ImportedBuild

import ch.epfl.scala.bsp4j.*
import tests.BaseSuite

class BspSessionTargetsSuite extends BaseSuite {
  private val shared = "file:/workspace/?id=parent"
  private val distinct = "file:/workspace/project/?id=parent"

  private def build(dir: String, uris: List[String]): ImportedBuild = {
    val ids = uris.map(new BuildTargetIdentifier(_))
    val targets = ids.map { id =>
      val deps =
        if (id.getUri == distinct) List(new BuildTargetIdentifier(shared))
        else Nil
      val target = new BuildTarget(
        id,
        ju.Collections.emptyList(),
        ju.Collections.singletonList("scala"),
        deps.asJava,
        new BuildTargetCapabilities(),
      )
      target.setDisplayName("parent")
      target
    }
    val options = ids.map(id =>
      new ScalacOptionsItem(
        id,
        ju.Collections.emptyList(),
        ju.Collections.emptyList(),
        dir,
      )
    )
    val sources = ids.map(id => new SourcesItem(id, ju.Collections.emptyList()))
    ImportedBuild.empty.copy(
      workspaceBuildTargets = new WorkspaceBuildTargetsResult(targets.asJava),
      scalacOptions = new ScalacOptionsResult(options.asJava),
      sources = new SourcesResult(sources.asJava),
    )
  }

  test("project-ref-keeps-root-options-and-meta-only-targets") {
    val root = build("root", List(shared))
    val meta = build("project", List(shared, distinct))
    val selected = meta.withoutTargets(root.targetUris)
    assertEquals(selected.targetUris, Set(distinct))
    val combined = root ++ selected
    assertEquals(
      combined.scalacOptions.getItems.asScala
        .map(i => i.getTarget.getUri -> i.getClassDirectory)
        .toList,
      List(shared -> "root", distinct -> "project"),
    )
    assertEquals(
      combined.sources.getItems.asScala.map(_.getTarget.getUri).toList,
      List(shared, distinct),
    )
    assertEquals(
      selected.workspaceBuildTargets.getTargets
        .get(0)
        .getDependencies
        .get(0)
        .getUri,
      shared,
    )
    assertEquals(meta.targetUris, Set(shared, distinct))
    assert(meta.withoutTargets(Set.empty) eq meta)
  }
}
