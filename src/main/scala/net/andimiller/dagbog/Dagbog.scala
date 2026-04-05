package net.andimiller.dagbog

import cats.effect.IO
import cats.syntax.all.*
import fs2.io.file.{Files, Path}
import net.andimiller.hedgehogs.DataGraph
import net.andimiller.hedgehogs.dag.visitor.DagVisitor

case class SiteConfig(
    sourceDir: String = ".",
    outputDir: String = "_site"
)

object Dagbog:
  def build(config: SiteConfig)(rules: SiteEnv ?=> SiteRules.Builder[Unit]): IO[Unit] =
    val srcPath = Path(config.sourceDir).absolute.normalize
    val outPath = Path(config.outputDir).absolute.normalize
    for
      _       <- Files[IO].createDirectories(outPath)
      runtime <- SiteRuntime.create(srcPath, outPath)
      graph    = SiteRules.buildGraph(rules(using runtime.siteEnv))
      _       <- checkBinaries(graph)
      visitor  = new SiteRulesVisitor(runtime)
      _       <- DagVisitor.runConcurrent(visitor)(graph).void
    yield ()

  def graph(rules: SiteRules.Builder[Unit]): String =
    val graph = SiteRules.buildGraph(rules)
    SiteRules.renderMermaid(graph)

  def clean(config: SiteConfig): IO[Unit] =
    val outPath = Path(config.outputDir).absolute.normalize
    Files[IO]
      .exists(outPath)
      .flatMap:
        case true  => Files[IO].deleteRecursively(outPath)
        case false => IO.unit

  def collectBinaries(graph: DataGraph[String, RuleAction, Unit]): Set[String] =
    graph.nodeMap.values.collect { case m: RuleAction.Match => m.binaries }.foldLeft(Set.empty[String])(_ ++ _)

  private def checkBinary(name: String): IO[Boolean] =
    IO.blocking { new ProcessBuilder("which", name).start().waitFor() == 0 }

  def checkBinaries(graph: DataGraph[String, RuleAction, Unit]): IO[Unit] =
    val required = collectBinaries(graph)
    required.toList.filterA(b => checkBinary(b).map(!_)).flatMap {
      case Nil     => IO.unit
      case missing => IO.raiseError(new RuntimeException(s"Missing required binaries: ${missing.sorted.mkString(", ")}"))
    }
