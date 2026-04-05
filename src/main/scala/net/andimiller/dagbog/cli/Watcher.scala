package net.andimiller.dagbog.cli

import cats.effect.*
import fs2.Stream
import fs2.concurrent.Topic
import fs2.io.file.{Files, Path}
import net.andimiller.dagbog.SiteConfig
import scala.concurrent.duration.*
import java.nio.file.FileSystems

object Watcher:
  def watchAndRebuild(
      config: SiteConfig,
      buildAction: IO[Unit],
      reloadTopic: Option[Topic[IO, Unit]] = None,
      inputPatterns: Set[String] = Set.empty
  ): Stream[IO, Unit] =
    val srcPath = Path(config.sourceDir).absolute.normalize
    val outPath = Path(config.outputDir).absolute.normalize

    val matchers = inputPatterns.map { pattern =>
      FileSystems.getDefault.getPathMatcher(s"glob:$pattern")
    }

    def matchesInput(p: Path): Boolean =
      if matchers.isEmpty then true
      else
        val rel = srcPath.toNioPath.relativize(p.absolute.normalize.toNioPath)
        matchers.exists(_.matches(rel))

    Files[IO]
      .watch(srcPath)
      .filter { event =>
        val eventPath = event match
          case fs2.io.file.Watcher.Event.Created(p, _)     => Some(p)
          case fs2.io.file.Watcher.Event.Modified(p, _)    => Some(p)
          case fs2.io.file.Watcher.Event.Deleted(p, _)     => Some(p)
          case fs2.io.file.Watcher.Event.Overflow(_)       => None
          case fs2.io.file.Watcher.Event.NonStandard(_, _) => None
        eventPath.forall(p => !p.absolute.normalize.startsWith(outPath) && matchesInput(p))
      }
      .debounce(300.millis)
      .evalMap { _ =>
        IO.println("Rebuilding...") *>
          buildAction.attempt.flatMap {
            case Right(_) =>
              IO.println("Build complete.") *>
                reloadTopic.fold(IO.unit)(_.publish1(()).void)
            case Left(e)  => IO.println(s"Build error: ${e.getMessage}")
          }
      }
