package net.andimiller.dagbog.cli

import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import fs2.Stream
import fs2.concurrent.Topic
import fs2.io.file.{Files, Path}
import munit.CatsEffectSuite
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.{Request, Status, Uri}
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import scala.concurrent.duration.*

class DevServerSuite extends CatsEffectSuite:
  given LoggerFactory[IO] = Slf4jFactory.create[IO]

  private val files                             = Files[IO]
  private val clientR: Resource[IO, Client[IO]] = EmberClientBuilder.default[IO].build

  private def withTempDir(f: Path => IO[Unit]): IO[Unit] =
    files.tempDirectory.use(f)

  private def writeFileInDir(dir: Path, name: String, content: String): IO[Unit] =
    Stream.emit(content).through(files.writeUtf8(dir / name)).compile.drain

  test("serves a file from the output directory") {
    withTempDir { dir =>
      for
        _   <- writeFileInDir(dir, "hello.txt", "hello world")
        port = Port.fromInt(0).get
        host = Host.fromString("127.0.0.1").get
        _   <- (DevServer.serve(dir, host, port), clientR).tupled.use { case (server, client) =>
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

  test("SSE endpoint emits reload event when topic is published to") {
    withTempDir { dir =>
      for
        topic <- Topic[IO, Unit]
        port   = Port.fromInt(0).get
        host   = Host.fromString("127.0.0.1").get
        body  <- (DevServer.serve(dir, host, port, Some(topic)), clientR).tupled.use { case (server, client) =>
                   val uri     = Uri.unsafeFromString(s"http://127.0.0.1:${server.address.getPort}/_livereload")
                   val listen  = client
                     .stream(Request[IO](uri = uri))
                     .flatMap(_.body.through(fs2.text.utf8.decode))
                     .compile
                     .string
                   val publish = IO.sleep(500.millis) *>
                     topic.publish1(()).void *>
                     IO.sleep(100.millis) *>
                     topic.close.void
                   (listen, publish).parMapN((data, _) => data)
                 }
      yield assert(body.contains("reload"))
    }
  }

  test("injects live reload script into HTML responses in watch mode") {
    withTempDir { dir =>
      for
        _     <- writeFileInDir(dir, "index.html", "<html><body></body></html>")
        topic <- Topic[IO, Unit]
        port   = Port.fromInt(0).get
        host   = Host.fromString("127.0.0.1").get
        body  <- (DevServer.serve(dir, host, port, Some(topic)), clientR).tupled.use { case (server, client) =>
                   val uri = Uri.unsafeFromString(s"http://127.0.0.1:${server.address.getPort}/index.html")
                   client.expect[String](uri)
                 }
      yield
        assert(body.contains("EventSource"))
        assert(body.contains("/_livereload"))
        assert(body.contains("</body>"))
    }
  }

  test("does not inject live reload script without topic") {
    withTempDir { dir =>
      for
        _    <- writeFileInDir(dir, "index.html", "<html><body></body></html>")
        port  = Port.fromInt(0).get
        host  = Host.fromString("127.0.0.1").get
        body <- (DevServer.serve(dir, host, port), clientR).tupled.use { case (server, client) =>
                  val uri = Uri.unsafeFromString(s"http://127.0.0.1:${server.address.getPort}/index.html")
                  client.expect[String](uri)
                }
      yield assert(!body.contains("EventSource"))
    }
  }
