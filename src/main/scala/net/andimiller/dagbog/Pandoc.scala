package net.andimiller.dagbog

import cats.effect.IO
import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets

object Pandoc:
  case class Options(
      from: String = "markdown+pipe_tables+yaml_metadata_block",
      to: String = "html",
      filters: List[String] = Nil,
      jsonFilters: List[String] = Nil
  )

  val defaultOptions: Options = Options()

  /** Run pandoc on the given markdown content, returning HTML */
  def run(content: String, options: Options = defaultOptions): IO[String] =
    IO.blocking {
      val cmd = List("pandoc", "-f", options.from, "-t", options.to) ++
        options.filters.flatMap(f => List("--filter", f)) ++
        options.jsonFilters.flatMap(f => List("--filter", f))

      val pb      = new ProcessBuilder(cmd*)
      pb.redirectErrorStream(false)
      val process = pb.start()

      // Write input
      val os = process.getOutputStream
      os.write(content.getBytes(StandardCharsets.UTF_8))
      os.close()

      // Read stdout
      val stdout = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)

      // Read stderr
      val stderr = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)

      val exitCode = process.waitFor()
      if exitCode != 0 then throw new RuntimeException(s"pandoc failed (exit $exitCode): $stderr")
      stdout
    }
