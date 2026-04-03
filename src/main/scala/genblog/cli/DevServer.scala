package genblog.cli

import cats.effect.*
import com.comcast.ip4s.{Host, Port}
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.Server
import org.http4s.server.staticcontent.*
import org.typelevel.log4cats.LoggerFactory
import org.typelevel.log4cats.slf4j.Slf4jFactory
import java.nio.file.Path

object DevServer:
  def serve(outputDir: Path, host: Host, port: Port): Resource[IO, Server] =
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    EmberServerBuilder
      .default[IO]
      .withHost(host)
      .withPort(port)
      .withHttpApp(fileService[IO](FileService.Config(outputDir.toString)).orNotFound)
      .build
