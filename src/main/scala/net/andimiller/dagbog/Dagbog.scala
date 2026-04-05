package net.andimiller.dagbog

import cats.effect.{IO, Ref}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import fs2.io.file.{Files, Path}
import fs2.Stream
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

  private[dagbog] def resolveNixPackages(binaries: Set[String], texlive: String): List[String] =
    val binToNix: Map[String, String] = Map(
      "pandoc"   -> "pandoc",
      "sass"     -> "sass",
      "cs"       -> "coursier",
      "pdflatex" -> texlive
    )
    val packages = binaries.map(b => binToNix.getOrElse(b, b))
    "scala-cli" :: packages.toList.sorted

  private val shebangPattern = """(#!nix-shell\s+-i\s+"[^"]+"\s+-p\s+)(.+)""".r

  private def parseCurrentPackages(line: String): Option[List[String]] =
    shebangPattern.findFirstMatchIn(line).map(_.group(2).trim.split("\\s+").toList)

  def updateShebang(rules: SiteRules.Builder[Unit], filePath: Path, texlive: String): IO[Unit] =
    val files      = Files[IO]
    val graph      = SiteRules.buildGraph(rules)
    val binaries   = collectBinaries(graph)
    val newPackages = resolveNixPackages(binaries, texlive)
    for
      _       <- IO.println(s"Updating shebang in $filePath")
      content <- files.readUtf8(filePath).compile.string
      lines    = content.split("\n", -1).toList
      idx      = lines.indexWhere(l => shebangPattern.matches(l))
      _       <- if idx < 0 then IO.raiseError(new RuntimeException(s"No nix-shell shebang line found in $filePath"))
                 else IO.unit
      current  = parseCurrentPackages(lines(idx)).getOrElse(Nil)
      _       <- IO.println(s"  current:  ${current.mkString(" ")}")
      _       <- IO.println(s"  computed: ${newPackages.mkString(" ")}")
      added    = newPackages.toSet -- current.toSet
      removed  = current.toSet -- newPackages.toSet
      _       <- IO.whenA(added.nonEmpty)(IO.println(s"  added:    ${added.toList.sorted.mkString(" ")}"))
      _       <- IO.whenA(removed.nonEmpty)(IO.println(s"  removed:  ${removed.toList.sorted.mkString(" ")}"))
      _       <- if current == newPackages then IO.println("  no changes")
                 else
                   val updated = lines.updated(idx, shebangPattern.replaceFirstIn(lines(idx), s"$$1${newPackages.mkString(" ")}"))
                   Stream.emit(updated.mkString("\n")).through(files.writeUtf8(filePath)).compile.drain *>
                     IO.println("  updated")
    yield ()
