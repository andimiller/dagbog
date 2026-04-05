package net.andimiller.dagbog

import cats.effect.{IO, Ref}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import fs2.io.file.{Files, Path}
import net.andimiller.dagbog.cli.{NodeStatus, ProgressDisplay, ProgressVisitor}
import net.andimiller.hedgehogs.DataGraph
import net.andimiller.hedgehogs.dag.visitor.DagVisitor
import org.typelevel.log4cats.noop.NoOpLogger

case class SiteConfig(
    sourceDir: String = ".",
    outputDir: String = "_site"
)

object Dagbog:
  def build(config: SiteConfig, functions: TemplateFunctions = Map.empty)(rules: SiteEnv ?=> SiteRules.Builder[Unit]): IO[Unit] =
    val srcPath = Path(config.sourceDir).absolute.normalize
    val outPath = Path(config.outputDir).absolute.normalize
    for
      _          <- Files[IO].createDirectories(outPath)
      runtime    <- SiteRuntime.create(srcPath, outPath, functions)
      graph       = SiteRules.buildGraph(rules(using runtime.siteEnv))
      _          <- checkBinaries(graph)
      statusRef  <- Ref.of[IO, Map[String, NodeStatus]](graph.nodes.map(_ -> NodeStatus.Waiting).toMap)
      renderLock <- Semaphore[IO](1)
      display     = new ProgressDisplay(graph, statusRef, renderLock)
      _          <- display.render
      noopLogger  = NoOpLogger[IO]
      visitor     = new ProgressVisitor(new SiteRulesVisitor(runtime, noopLogger), statusRef, display)
      _          <- DagVisitor.runConcurrent(visitor)(graph).void
      _          <- IO.println("")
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
    graph.nodeMap.values
      .collect {
        case m: RuleAction.Match     => m.binaries
        case m: RuleAction.MatchWith => m.binaries
      }
      .foldLeft(Set.empty[String])(_ ++ _)

  private def checkBinary(name: String): IO[Boolean] =
    IO.blocking { new ProcessBuilder("which", name).start().waitFor() == 0 }

  def collectInputPatterns(graph: DataGraph[String, RuleAction, Unit]): Set[String] =
    val globs            = graph.nodeMap.values
      .collect {
        case m: RuleAction.Match     => Set(m.glob)
        case m: RuleAction.MatchWith => Set(m.glob)
        case l: RuleAction.LoadAll   => Set(l.glob)
        case b: RuleAction.BuildTags => Set(b.glob)
      }
      .foldLeft(Set.empty[String])(_ ++ _)
    val templates        = graph.nodeMap.values.collect { case m: RuleAction.Match => m.templates.toSet }.foldLeft(Set.empty[String])(_ ++ _)
    val templateDirGlobs = templates.flatMap { t =>
      val idx = t.lastIndexOf('/')
      if idx >= 0 then Some(t.substring(0, idx) + "/*") else None
    }
    globs ++ templates ++ templateDirGlobs

  def checkBinaries(graph: DataGraph[String, RuleAction, Unit]): IO[Unit] =
    val required = collectBinaries(graph)
    required.toList.filterA(b => checkBinary(b).map(!_)).flatMap {
      case Nil     => IO.unit
      case missing => IO.raiseError(new RuntimeException(s"Missing required binaries: ${missing.sorted.mkString(", ")}"))
    }
