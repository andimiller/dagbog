package genblog.cli

import cats.effect.*
import fs2.Stream
import fs2.concurrent.Topic
import fs2.io.file.{Files, Path as Fs2Path}
import genblog.{GenBlog, SiteBuilder, SiteConfig}
import scala.concurrent.duration.*

object Watcher:
  def watchAndRebuild(
      config: SiteConfig,
      rules: SiteBuilder => IO[Unit],
      reloadTopic: Option[Topic[IO, Unit]] = None,
  ): Stream[IO, Unit] =
    val srcPath = Fs2Path.fromNioPath(java.nio.file.Path.of(config.sourceDir).toAbsolutePath.normalize)
    val outPath = Fs2Path.fromNioPath(java.nio.file.Path.of(config.outputDir).toAbsolutePath.normalize)

    Files[IO]
      .watch(srcPath)
      .filter { event =>
        // Filter out events from the output directory to prevent rebuild loops
        val eventPath = event match
          case fs2.io.file.Watcher.Event.Created(p, _)   => Some(p)
          case fs2.io.file.Watcher.Event.Modified(p, _)  => Some(p)
          case fs2.io.file.Watcher.Event.Deleted(p, _)   => Some(p)
          case fs2.io.file.Watcher.Event.Overflow(_)         => None
          case fs2.io.file.Watcher.Event.NonStandard(_, _)   => None
        eventPath.forall(p => !p.toNioPath.toAbsolutePath.normalize.startsWith(outPath.toNioPath))
      }
      .debounce(300.millis)
      .evalMap { _ =>
        IO.println("Rebuilding...") *>
          GenBlog.build(config)(rules).attempt.flatMap {
            case Right(_) =>
              IO.println("Build complete.") *>
                reloadTopic.fold(IO.unit)(_.publish1(()).void)
            case Left(e) => IO.println(s"Build error: ${e.getMessage}")
          }
      }
