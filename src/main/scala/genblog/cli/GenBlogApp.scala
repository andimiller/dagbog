package genblog.cli

import cats.effect.*
import com.monovore.decline.Opts
import com.monovore.decline.effect.*
import fs2.concurrent.Topic
import genblog.{GenBlog, SiteBuilder, SiteConfig}
import java.nio.file.Path

abstract class GenBlogApp(
    name: String,
    header: String,
    version: String = "0.1.0",
) extends CommandIOApp(
      name = name,
      header = header,
      version = version,
    ):

  def rules(builder: SiteBuilder): IO[Unit]

  def config: SiteConfig = SiteConfig()

  override def main: Opts[IO[ExitCode]] =
    Commands.all.map {
      case Command.Build(common) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        GenBlog.build(cfg)(rules).as(ExitCode.Success)

      case Command.Serve(common, server) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        val outPath = Path.of(cfg.outputDir).toAbsolutePath.normalize
        GenBlog.build(cfg)(rules) *>
          IO.println(s"Serving at http://${server.host}:${server.port}") *>
          DevServer.serve(outPath, server.host, server.port).useForever

      case Command.Clean(common) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        GenBlog.clean(cfg).as(ExitCode.Success)

      case Command.Watch(common, server) =>
        val cfg = config.copy(sourceDir = common.sourceDir, outputDir = common.outputDir)
        val outPath = Path.of(cfg.outputDir).toAbsolutePath.normalize
        Topic[IO, Unit].flatMap { topic =>
          GenBlog.build(cfg)(rules) *>
            IO.println(s"Serving at http://${server.host}:${server.port}") *>
            DevServer.serve(outPath, server.host, server.port, Some(topic)).use { _ =>
              IO.println("Watching for changes...") *>
                Watcher.watchAndRebuild(cfg, rules, Some(topic)).compile.drain
            }.as(ExitCode.Success)
        }
    }
