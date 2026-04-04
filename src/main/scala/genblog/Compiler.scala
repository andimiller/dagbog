package genblog

import cats.Monoid
import cats.effect.IO
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files as Fs2Files, Path as Fs2Path}
import java.nio.file.{Files, Path}
import java.nio.charset.StandardCharsets

/** A Compiler reads an Item and produces a new Item. Compilers compose via flatMap to form pipelines. The Set[String] tracks required CLI
  * binaries.
  */
opaque type Compiler[A] = (Set[String], Item[String] => IO[Item[A]])

object Compiler:
  extension [A](c: Compiler[A])
    def run(item: Item[String]): IO[Item[A]] = c._2(item)

    def binaries: Set[String] = c._1

    def map[B](f: A => B): Compiler[B] =
      (c._1, item => c._2(item).map(_.mapBody(f)))

    def flatMap[B](f: Item[A] => IO[Item[B]]): Compiler[B] =
      (c._1, item => c._2(item).flatMap(f))

  extension (c: Compiler[String])
    /** Apply a template file to this compiler's output */
    def applyTemplate(templatePath: String, ctx: Context)(using site: SiteEnv): Compiler[String] =
      (
        c._1,
        item =>
          for
            compiled  <- c._2(item)
            tmplExprs <- site.loadTemplate(templatePath)
            rendered  <- Template.render(tmplExprs, ctx, compiled, site.loadTemplate)
          yield compiled.copy(body = rendered)
      )

    /** Treat the item's body as a template and apply it with the given context */
    def applyAsTemplate(ctx: Context)(using site: SiteEnv): Compiler[String] =
      (
        c._1,
        item =>
          for
            compiled <- c._2(item)
            exprs    <- IO.fromEither(Template.parse(compiled.body).left.map(e => new RuntimeException(e)))
            rendered <- Template.render(exprs, ctx, compiled, site.loadTemplate)
          yield compiled.copy(body = rendered)
      )

    /** Relativize URLs in the output */
    def relativizeUrls: Compiler[String] =
      (
        c._1,
        item =>
          for
            compiled <- c._2(item)
            result    = RelativizeUrls.relativize(compiled.body, compiled.identifier)
          yield compiled.copy(body = result)
      )

  /** Monoid for sequential composition of Compiler[String] pipelines */
  given Monoid[Compiler[String]] with
    def empty: Compiler[String]                                             = Compiler.copy
    def combine(x: Compiler[String], y: Compiler[String]): Compiler[String] =
      (x._1 ++ y._1, item => x._2(item).flatMap(y._2))

  /** Copy a file as-is (binary copy) */
  val copy: Compiler[String] = (Set.empty, item => IO.pure(item))

  /** Read the source file body (stripping frontmatter) */
  val getResourceBody: Compiler[String] = (Set.empty, item => IO.pure(item)) // body is already loaded with frontmatter stripped

  /** Create an item from a string body (for create rules) */
  def makeItem(body: String): Compiler[String] = (Set.empty, item => IO.pure(item.copy(body = body)))

  /** Compile markdown to HTML via pandoc */
  def pandoc(
      options: Pandoc.Options = Pandoc.defaultOptions
  ): Compiler[String] =
    (
      Set("pandoc"),
      item =>
        Pandoc.run(item.body, options).map { html =>
          item.copy(body = html)
        }
    )

  /** Compile SCSS to CSS via sass CLI */
  def sass(using site: SiteEnv): Compiler[String] =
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
  ): Compiler[String] =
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
                        inputFile = inputFile.toNioPath,
                        outputDir = tmpOut.toNioPath,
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
  val css: Compiler[String] = (Set.empty, item => IO.pure(item))

/** Environment passed implicitly to compilers that need site-level access */
trait SiteEnv:
  def sourceDir: Path
  def outputDir: Path
  def loadTemplate(path: String): IO[List[TemplateExpr]]
