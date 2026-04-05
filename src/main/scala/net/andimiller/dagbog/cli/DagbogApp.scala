package net.andimiller.dagbog.cli

import cats.effect.*
import com.monovore.decline.Opts
import com.monovore.decline.effect.*
import fs2.concurrent.Topic
import fs2.io.file.Path
import net.andimiller.dagbog.{Dagbog, SiteConfig, SiteEnv, SiteRules, TemplateFunctions}

abstract class DagbogApp(
    name: String,
    header: String,
    version: String = "0.1.0"
) extends CommandIOApp(
      name = name,
      header = header,
      version = version
    ):

  def rules: SiteEnv ?=> SiteRules.Builder[Unit]

  def config: SiteConfig = SiteConfig()

  def functions: TemplateFunctions = Map.empty

  def texlive: String = "texliveSmall"

  override def main: Opts[IO[ExitCode]] =
    Commands.all.map {
      case Command.Build(common) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        Dagbog.build(cfg, functions)(rules).as(ExitCode.Success)

      case Command.Serve(common, server) =>
        val cfg     = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        val outPath = Path(cfg.outputDir).absolute.normalize
        Dagbog.build(cfg, functions)(rules) *>
          IO.println(s"Serving at http://${server.host}:${server.port}") *>
          DevServer.serve(outPath, server.host, server.port).useForever

      case Command.Clean(common) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        Dagbog.clean(cfg).as(ExitCode.Success)

      case Command.Graph() =>
        IO.println(Dagbog.graph(rules(using dummySiteEnv))).as(ExitCode.Success)

      case Command.UpdateShebang() =>
        val scriptFile = Path(System.getProperty("sun.java.command").split(" ").head.stripSuffix("$") + ".scala")
        Dagbog.updateShebang(rules(using dummySiteEnv), scriptFile, texlive).as(ExitCode.Success)

      case Command.Watch(common, server) =>
        val cfg           = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        val outPath       = Path(cfg.outputDir).absolute.normalize
        val graph         = SiteRules.buildGraph(rules(using dummySiteEnv))
        val inputPatterns = Dagbog.collectInputPatterns(graph)
        Topic[IO, Unit].flatMap { topic =>
          Dagbog.build(cfg, functions)(rules) *>
            IO.println(s"Serving at http://${server.host}:${server.port}") *>
            DevServer
              .serve(outPath, server.host, server.port, Some(topic))
              .use { _ =>
                IO.println("Watching for changes...") *>
                  Watcher.watchAndRebuild(cfg, Dagbog.build(cfg, functions)(rules), Some(topic), inputPatterns).compile.drain.background.useForever
              }
        }
    }

  private val dummySiteEnv: SiteEnv = new SiteEnv:
    def sourceDir: Path                                                          = Path(".")
    def outputDir: Path                                                          = Path("_site")
    def loadTemplate(path: String): IO[List[net.andimiller.dagbog.TemplateExpr]] = IO.pure(Nil)
