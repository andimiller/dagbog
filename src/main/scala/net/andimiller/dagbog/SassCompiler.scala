package net.andimiller.dagbog

import cats.effect.IO
import fs2.io.file.Path
import java.nio.charset.StandardCharsets

object SassCompiler:
  /** Detect whether the sass CLI accepts --no-source-map (dart-sass) or --sourcemap=none (ruby sass) */
  private lazy val noSourceMapFlag: String =
    val pb       = new ProcessBuilder("sass", "--no-source-map", "--help")
    pb.redirectErrorStream(true)
    val process  = pb.start()
    process.getInputStream.readAllBytes()
    val exitCode = process.waitFor()
    if exitCode == 0 then "--no-source-map" else "--sourcemap=none"

  /** Compile an SCSS file to CSS using the sass CLI */
  def compile(inputPath: Path): IO[String] =
    IO.blocking {
      val cmd      = List("sass", "--style=compressed", noSourceMapFlag, inputPath.toString)
      val pb       = new ProcessBuilder(cmd*)
      pb.redirectErrorStream(false)
      val process  = pb.start()
      val stdout   = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
      val stderr   = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
      val exitCode = process.waitFor()
      if exitCode != 0 then throw new RuntimeException(s"sass failed (exit $exitCode): $stderr")
      stdout
    }
