package genblog.cli

import cats.effect.*
import com.monovore.decline.Opts
import com.monovore.decline.effect.*
import fs2.concurrent.Topic
import genblog.{GenBlog, SiteConfig, SiteEnv, SiteRules}
import java.nio.file.Path

abstract class GenBlogApp(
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

  override def main: Opts[IO[ExitCode]] =
    Commands.all.map {
      case Command.Build(common) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        GenBlog.build(cfg)(rules).as(ExitCode.Success)

      case Command.Serve(common, server) =>
        val cfg     = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        val outPath = Path.of(cfg.outputDir).toAbsolutePath.normalize
        GenBlog.build(cfg)(rules) *>
          IO.println(s"Serving at http://${server.host}:${server.port}") *>
          DevServer.serve(outPath, server.host, server.port).useForever

      case Command.Clean(common) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        GenBlog.clean(cfg).as(ExitCode.Success)

      case Command.Graph() =>
        IO.println(GenBlog.graph(rules(using dummySiteEnv))).as(ExitCode.Success)

      case Command.Watch(common, server) =>
        val cfg     = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        val outPath = Path.of(cfg.outputDir).toAbsolutePath.normalize
        Topic[IO, Unit].flatMap { topic =>
          GenBlog.build(cfg)(rules) *>
            IO.println(s"Serving at http://${server.host}:${server.port}") *>
            DevServer
              .serve(outPath, server.host, server.port, Some(topic))
              .use { _ =>
                IO.println("Watching for changes...") *>
                  Watcher.watchAndRebuild(cfg, GenBlog.build(cfg)(rules), Some(topic)).compile.drain
              }
              .as(ExitCode.Success)
        }
    }

  private val dummySiteEnv: SiteEnv = new SiteEnv:
    def sourceDir: Path                                            = Path.of(".")
    def outputDir: Path                                            = Path.of("_site")
    def loadTemplate(path: String): IO[List[genblog.TemplateExpr]] = IO.pure(Nil)
