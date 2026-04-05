package net.andimiller.dagbog

import cats.effect.IO
import fs2.io.file.Path
import java.nio.charset.StandardCharsets

/** Run mdoc via Coursier for Scala-executable documentation */
object MdocRunner:
  case class MdocConfig(
      inputFile: Path,
      outputDir: Path,
      dependencies: List[String],
      mdocVersion: String = "2.5.1",
      scalaVersion: String = "3"
  )

  /** Fetch classpath for dependencies using coursier */
  private def fetchClasspath(deps: List[String]): IO[String] =
    if deps.isEmpty then IO.pure("")
    else
      IO.blocking {
        val cmd      = List("cs", "fetch", "-p") ++ deps
        val pb       = new ProcessBuilder(cmd*)
        pb.redirectErrorStream(false)
        val process  = pb.start()
        val stdout   = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8).trim
        val stderr   = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
        val exitCode = process.waitFor()
        if exitCode != 0 then throw new RuntimeException(s"cs fetch failed: $stderr")
        stdout
      }

  /** Run mdoc on a single file */
  def run(config: MdocConfig): IO[Unit] =
    for
      classpath <- fetchClasspath(config.dependencies)
      _         <- IO.blocking {
                     val mdocArtifact = s"org.scalameta:mdoc_${config.scalaVersion}:${config.mdocVersion}"
                     val cmd          = List("cs", "launch", mdocArtifact, "--") ++
                       (if classpath.nonEmpty then List("--classpath", classpath) else Nil) ++
                       List("--in", config.inputFile.toString, "--out", config.outputDir.toString)

                     val pb       = new ProcessBuilder(cmd*)
                     pb.redirectErrorStream(true)
                     val process  = pb.start()
                     val output   = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
                     val exitCode = process.waitFor()
                     if exitCode != 0 then throw new RuntimeException(s"mdoc failed (exit $exitCode):\n$output")
                   }
    yield ()
