package net.andimiller.dagbog

import cats.Monoid
import cats.effect.IO
import cats.syntax.all.*
import fs2.{Chunk, Stream}
import fs2.io.file.{Files as Fs2Files, Path as Fs2Path}
import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets

/** A Compiler reads an Item[I] and produces a new Item[O]. Compilers compose via flatMap to form pipelines. The Set[String] tracks required
  * CLI binaries.
  */
opaque type Compiler[I, O] = (Set[String], Item[I] => IO[Item[O]])

object Compiler:
  extension [I, O](c: Compiler[I, O])
    def run(item: Item[I]): IO[Item[O]] = c._2(item)

    def binaries: Set[String] = c._1

    def map[B](f: O => B): Compiler[I, B] =
      (c._1, item => c._2(item).map(_.mapBody(f)))

    def flatMap[B](f: Item[O] => IO[Item[B]]): Compiler[I, B] =
      (c._1, item => c._2(item).flatMap(f))

  extension (c: Compiler[String, String])
    /** Apply a template file to this compiler's output */
    def applyTemplate(templatePath: String, ctx: Context)(using site: SiteEnv): Compiler[String, String] =
      (
        c._1,
        item =>
          for
            compiled  <- c._2(item)
            tmplExprs <- site.loadTemplate(templatePath)
            rendered  <- Template.render(tmplExprs, ctx, compiled, site.loadTemplate, site.functions)
          yield compiled.copy(body = rendered)
      )

    /** Treat the item's body as a template and apply it with the given context */
    def applyAsTemplate(ctx: Context)(using site: SiteEnv): Compiler[String, String] =
      (
        c._1,
        item =>
          for
            compiled <- c._2(item)
            exprs    <- IO.fromEither(Template.parse(compiled.body).left.map(e => new RuntimeException(e)))
            rendered <- Template.render(exprs, ctx, compiled, site.loadTemplate, site.functions)
          yield compiled.copy(body = rendered)
      )

    /** Relativize URLs in the output */
    def relativizeUrls: Compiler[String, String] =
      (
        c._1,
        item =>
          for
            compiled <- c._2(item)
            result    = RelativizeUrls.relativize(compiled.body, compiled.identifier)
          yield compiled.copy(body = result)
      )

  /** Monoid for sequential composition of Compiler[String, String] pipelines */
  given Monoid[Compiler[String, String]] with
    def empty: Compiler[String, String]                                                             = Compiler.copy
    def combine(x: Compiler[String, String], y: Compiler[String, String]): Compiler[String, String] =
      (x._1 ++ y._1, item => x._2(item).flatMap(y._2))

  /** Copy a file as-is (pass through unchanged) */
  def copy[T]: Compiler[T, T] = (Set.empty, item => IO.pure(item))

  /** Read the source file body (stripping frontmatter) */
  val getResourceBody: Compiler[String, String] = (Set.empty, item => IO.pure(item))

  /** Create an item from a string body (for create rules) */
  def makeItem(body: String): Compiler[String, String] = (Set.empty, item => IO.pure(item.copy(body = body)))

  /** Compile via pandoc, generic over input and output types. Uses temp files so pandoc can handle binary formats (e.g. PDF output). */
  def pandoc[I, O](
      options: Pandoc.Options = Pandoc.defaultOptions
  )(using writer: ItemWriter[I], reader: ItemReader[O]): Compiler[I, O] =
    val bins = if options.to == "pdf" then Set("pandoc", "pdflatex") else Set("pandoc")
    (
      bins,
      item =>
        val files = Fs2Files[IO]
        files.tempDirectory.use { tmpDir =>
          val inputFile  = tmpDir / "input.md"
          val outputFile = tmpDir / ("output." + options.to)
          val cmd        = List("pandoc", "-f", options.from, "-t", options.to) ++
            options.filters.flatMap(f => List("--filter", f)) ++
            options.jsonFilters.flatMap(f => List("--filter", f)) ++
            options.extraArgs ++
            List(inputFile.toString, "-o", outputFile.toString)
          for
            _      <- writer.write(inputFile, item.body)(using files)
            _      <- IO.blocking {
                        val pb      = new ProcessBuilder(cmd*)
                        pb.redirectErrorStream(false)
                        val process = pb.start()
                        val stderr  = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
                        val exitCode = process.waitFor()
                        if exitCode != 0 then throw new RuntimeException(s"pandoc failed (exit $exitCode): $stderr")
                      }
            result <- reader.read(outputFile)(using files)
          yield item.mapBody(_ => result._2)
        }
    )

  /** Compile SCSS to CSS via sass CLI */
  def sass(using site: SiteEnv): Compiler[String, String] =
    (
      Set("sass"),
      item =>
        val inputPath = site.sourceDir.resolve(item.identifier)
        SassCompiler.compile(inputPath).map { css =>
          item.copy(body = css)
        }
    )

  /** Compile markdown through mdoc, reading deps and Scala version from frontmatter */
  def mdoc(
      mdocVersion: String = "2.5.1",
      defaultScalaVersion: String = "3"
  ): Compiler[String, String] =
    (
      Set("cs"),
      item =>
        val deps     = item.metadata.getList("mdoc-deps").getOrElse(Nil)
        val scalaVer = item.metadata
          .getString("mdoc-scala-version")
          .getOrElse(defaultScalaVersion)
        val files    = Fs2Files[IO]
        (files.tempDirectory, files.tempDirectory).tupled.use { (tmpIn, tmpOut) =>
          val inputFile = tmpIn / "input.md"
          for
            _      <- Stream.emit(item.body).through(files.writeUtf8(inputFile)).compile.drain
            config  = MdocRunner.MdocConfig(
                        inputFile = inputFile,
                        outputDir = tmpOut,
                        dependencies = deps,
                        mdocVersion = mdocVersion,
                        scalaVersion = scalaVer
                      )
            _      <- MdocRunner.run(config)
            output <- files.readUtf8(tmpOut / "input.md").compile.string
          yield item.copy(body = output)
        }
    )

  /** Read a CSS file */
  val css: Compiler[String, String] = (Set.empty, item => IO.pure(item))

  /** Pipe item body through an external command's stdin/stdout as UTF-8 text */
  def exec(command: String, args: String*): Compiler[String, String] =
    (
      Set(command),
      item =>
        IO.blocking {
          val cmd     = command +: args.toList
          val pb      = new ProcessBuilder(cmd*)
          pb.redirectErrorStream(false)
          val process = pb.start()

          val os = process.getOutputStream
          os.write(item.body.getBytes(StandardCharsets.UTF_8))
          os.close()

          val stdout   = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
          val stderr   = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
          val exitCode = process.waitFor()
          if exitCode != 0 then throw new RuntimeException(s"$command failed (exit $exitCode): $stderr")
          item.copy(body = stdout)
        }
    )

  /** Pipe item body bytes through an external command's stdin/stdout */
  def execBinary(command: String, args: String*): Compiler[ByteVector, ByteVector] =
    (
      Set(command),
      item =>
        IO.blocking {
          val cmd     = command +: args.toList
          val pb      = new ProcessBuilder(cmd*)
          pb.redirectErrorStream(false)
          val process = pb.start()

          val os = process.getOutputStream
          os.write(item.body.toArray)
          os.close()

          val stdout   = process.getInputStream.readAllBytes()
          val stderr   = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
          val exitCode = process.waitFor()
          if exitCode != 0 then throw new RuntimeException(s"$command failed (exit $exitCode): $stderr")
          item.copy(body = ByteVector.view(stdout))
        }
    )

  /** Pipe item body through an external command that operates on file paths (e.g. ImageMagick, ffmpeg). Writes input to a temp file, runs
    * the command with args derived from input/output paths, reads output.
    */
  def execBinaryFile(command: String)(args: Fs2Path => List[String])(using site: SiteEnv): Compiler[ByteVector, ByteVector] =
    (
      Set(command),
      item =>
        val files = Fs2Files[IO]
        files.tempDirectory.use { tmpDir =>
          val inputFile  = tmpDir / "input"
          val outputFile = tmpDir / "output"
          for
            _        <- Stream.chunk(Chunk.byteVector(item.body)).through(files.writeAll(inputFile)).compile.drain
            cmd       = command +: args(inputFile)
            _        <- IO.blocking {
                          val pb       = new ProcessBuilder((cmd :+ outputFile.toString)*)
                          pb.redirectErrorStream(false)
                          val process  = pb.start()
                          val stderr   = new String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8)
                          val exitCode = process.waitFor()
                          if exitCode != 0 then throw new RuntimeException(s"$command failed (exit $exitCode): $stderr")
                        }
            outBytes <- files.readAll(outputFile).compile.to(Chunk)
          yield item.copy(body = ByteVector.view(outBytes.toArray))
        }
    )

/** Environment passed implicitly to compilers that need site-level access */
trait SiteEnv:
  def sourceDir: Fs2Path
  def outputDir: Fs2Path
  def loadTemplate(path: String): IO[List[TemplateExpr]]
  def functions: TemplateFunctions = Map.empty
