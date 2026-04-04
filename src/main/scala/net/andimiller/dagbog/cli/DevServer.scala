package net.andimiller.dagbog.cli

import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import fs2.Stream
import fs2.concurrent.Topic
import fs2.io.file.Path
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.headers.`Content-Length`
import org.http4s.server.Server
import org.http4s.server.staticcontent.*
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory

object DevServer:
  private val liveReloadScript =
    """<script>new EventSource("/_livereload").onmessage = () => location.reload()</script>"""

  def serve(
      outputDir: Path,
      host: Host,
      port: Port,
      reloadTopic: Option[Topic[IO, Unit]] = None
  ): Resource[IO, Server] =
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val files               = fileService[IO](FileService.Config(outputDir.toString))

    val httpApp = reloadTopic match
      case Some(topic) =>
        val sse = HttpRoutes.of[IO] { case GET -> Root / "_livereload" =>
          Ok(topic.subscribe(10).map(_ => ServerSentEvent(Some("reload"))))
        }
        (sse <+> injectLiveReload(files)).orNotFound
      case None        =>
        files.orNotFound

    EmberServerBuilder
      .default[IO]
      .withHost(host)
      .withPort(port)
      .withHttpApp(httpApp)
      .build

  private def injectLiveReload(service: HttpRoutes[IO]): HttpRoutes[IO] =
    HttpRoutes { req =>
      service(req).semiflatMap { response =>
        val isHtml = response.contentType.exists(_.mediaType == MediaType.text.html)
        if isHtml then
          response.as[String].map { body =>
            val injected = body.replace("</body>", s"$liveReloadScript</body>")
            val bytes    = injected.getBytes("UTF-8")
            response
              .withBodyStream(Stream.chunk(fs2.Chunk.array(bytes)))
              .putHeaders(`Content-Length`.unsafeFromLong(bytes.length.toLong))
          }
        else IO.pure(response)
      }
    }
