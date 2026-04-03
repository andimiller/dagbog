package genblog

import cats.effect.IO
import java.nio.file.{Files, Path}
import java.nio.charset.StandardCharsets

/** A Compiler reads an Item and produces a new Item.
  * Compilers compose via flatMap to form pipelines.
  */
opaque type Compiler[A] = Item[String] => IO[Item[A]]

object Compiler:
  extension [A](c: Compiler[A])
    def run(item: Item[String]): IO[Item[A]] = c(item)

    def map[B](f: A => B): Compiler[B] =
      item => c(item).map(_.mapBody(f))

    def flatMap[B](f: Item[A] => IO[Item[B]]): Compiler[B] =
      item => c(item).flatMap(f)

  extension (c: Compiler[String])
    /** Apply a template file to this compiler's output */
    def applyTemplate(templatePath: String, ctx: Context)(using site: SiteEnv): Compiler[String] =
      item =>
        for
          compiled <- c(item)
          tmplExprs <- site.loadTemplate(templatePath)
          rendered <- Template.render(tmplExprs, ctx, compiled, site.loadTemplate)
        yield compiled.copy(body = rendered)

    /** Treat the item's body as a template and apply it with the given context */
    def applyAsTemplate(ctx: Context)(using site: SiteEnv): Compiler[String] =
      item =>
        for
          compiled <- c(item)
          exprs <- IO.fromEither(Template.parse(compiled.body).left.map(e => new RuntimeException(e)))
          rendered <- Template.render(exprs, ctx, compiled, site.loadTemplate)
        yield compiled.copy(body = rendered)

    /** Relativize URLs in the output */
    def relativizeUrls: Compiler[String] =
      item =>
        for
          compiled <- c(item)
          result = RelativizeUrls.relativize(compiled.body, compiled.identifier)
        yield compiled.copy(body = result)

  /** Copy a file as-is (binary copy) */
  val copy: Compiler[String] = item =>
    IO.pure(item)

  /** Read the source file body (stripping frontmatter) */
  val getResourceBody: Compiler[String] = item =>
    IO.pure(item) // body is already loaded with frontmatter stripped

  /** Create an item from a string body (for create rules) */
  def makeItem(body: String): Compiler[String] = item =>
    IO.pure(item.copy(body = body))

  /** Compile markdown to HTML via pandoc */
  def pandoc(
      options: Pandoc.Options = Pandoc.defaultOptions,
  ): Compiler[String] =
    item =>
      Pandoc.run(item.body, options).map { html =>
        item.copy(body = html)
      }

  /** Compile SCSS to CSS via sass CLI */
  def sass(using site: SiteEnv): Compiler[String] =
    item =>
      val inputPath = site.sourceDir.resolve(item.identifier)
      SassCompiler.compile(inputPath).map { css =>
        item.copy(body = css)
      }

  /** Read a CSS file */
  val css: Compiler[String] = item =>
    IO.pure(item)

/** Environment passed implicitly to compilers that need site-level access */
trait SiteEnv:
  def sourceDir: Path
  def outputDir: Path
  def loadTemplate(path: String): IO[List[TemplateExpr]]
