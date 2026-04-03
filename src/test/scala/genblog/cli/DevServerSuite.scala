package genblog.cli

import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import munit.CatsEffectSuite
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.{Request, Status, Uri}
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import java.nio.file.{Files, Path}

class DevServerSuite extends CatsEffectSuite:
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val clientR: Resource[IO, Client[IO]] = EmberClientBuilder.default[IO].build

  private def withTempDir(f: Path => IO[Unit]): IO[Unit] =
    Resource
      .make(IO.blocking(Files.createTempDirectory("devserver-test")))(dir =>
        IO.blocking {
          Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))
        }
      )
      .use(f)

  test("serves a file from the output directory") {
    withTempDir { dir =>
      for
        _ <- IO.blocking(Files.writeString(dir.resolve("hello.txt"), "hello world"))
        port = Port.fromInt(0).get
        host = Host.fromString("127.0.0.1").get
        _ <- (DevServer.serve(dir, host, port), clientR).tupled.use { case (server, client) =>
          val uri = Uri.unsafeFromString(s"http://127.0.0.1:${server.address.getPort}/hello.txt")
          client.expect[String](uri).map { body =>
            assertEquals(body, "hello world")
          }
        }
      yield ()
    }
  }

  test("returns 404 for non-existent paths") {
    withTempDir { dir =>
      val port = Port.fromInt(0).get
      val host = Host.fromString("127.0.0.1").get
      (DevServer.serve(dir, host, port), clientR).tupled.use { case (server, client) =>
        val uri = Uri.unsafeFromString(s"http://127.0.0.1:${server.address.getPort}/nope.txt")
        client.status(Request[IO](uri = uri)).map { status =>
          assertEquals(status, Status.NotFound)
        }
      }
    }
  }
