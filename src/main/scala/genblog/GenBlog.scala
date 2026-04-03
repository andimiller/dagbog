package genblog

import cats.effect.IO
import cats.syntax.all.*
import java.nio.file.{Files, Path, FileSystems, PathMatcher}
import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*

case class SiteConfig(
    sourceDir: String = ".",
    outputDir: String = "_site",
)

object GenBlog:
  def build(config: SiteConfig)(rules: SiteBuilder => IO[Unit]): IO[Unit] =
    val srcPath = Path.of(config.sourceDir).toAbsolutePath.normalize
    val outPath = Path.of(config.outputDir).toAbsolutePath.normalize
    val builder = new SiteBuilder(srcPath, outPath)
    for
      _ <- IO.blocking(Files.createDirectories(outPath))
      _ <- rules(builder)
    yield ()

  def clean(config: SiteConfig): IO[Unit] =
    val outPath = Path.of(config.outputDir).toAbsolutePath.normalize
    IO.blocking {
      if Files.exists(outPath) then
        Files.walk(outPath)
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(Files.delete(_))
    }

class SiteBuilder(val srcPath: Path, val outPath: Path):
  private val templateCache = scala.collection.concurrent.TrieMap.empty[String, List[TemplateExpr]]

  // Store compiled items for loadAll
  private val compiledItems = scala.collection.concurrent.TrieMap.empty[String, Item[String]]

  given SiteEnv with
    def sourceDir: Path = srcPath
    def outputDir: Path = outPath
    def loadTemplate(path: String): IO[List[TemplateExpr]] =
      SiteBuilder.this.loadTemplate(path)

  def loadTemplate(path: String): IO[List[TemplateExpr]] =
    templateCache.get(path) match
      case Some(exprs) => IO.pure(exprs)
      case None =>
        val tmplPath = srcPath.resolve(path)
        for
          content <- IO.blocking(new String(Files.readAllBytes(tmplPath), StandardCharsets.UTF_8))
          exprs <- IO.fromEither(Template.parse(content).left.map(e => new RuntimeException(e)))
          _ = templateCache.update(path, exprs)
        yield exprs

  /** Match files against a glob pattern, compile each, and write to output */
  def match_(glob: String)(route: Route, compiler: Compiler[String]): IO[Unit] =
    for
      files <- listFiles(glob)
      _ <- files.traverse_ { file =>
        val relPath = srcPath.relativize(file).toString
        val outRelPath = route(relPath)
        for
          item <- loadItem(relPath)
          compiled <- compiler.run(item)
          routed = compiled.copy(identifier = outRelPath)
          _ = compiledItems.update(relPath, routed)
          _ <- writeOutput(outRelPath, routed.body)
        yield ()
      }
    yield ()

  /** Create a file from scratch */
  def create(path: String)(compiler: IO[Item[String]]): IO[Unit] =
    for
      item <- compiler
      _ = compiledItems.update(path, item)
      _ <- writeOutput(path, item.body)
    yield ()

  /** Load all items matching a glob (must have been compiled already, or load from source) */
  def loadAll(glob: String): IO[List[Item[String]]] =
    for
      files <- listFiles(glob)
      items <- files.traverse { file =>
        val relPath = srcPath.relativize(file).toString
        compiledItems.get(relPath) match
          case Some(item) => IO.pure(item)
          case None       => loadItem(relPath)
      }
    yield items

  /** Load all items from specific paths */
  def loadAll(paths: List[String]): IO[List[Item[String]]] =
    paths.traverse { path =>
      compiledItems.get(path) match
        case Some(item) => IO.pure(item)
        case None       => loadItem(path)
    }

  /** Build tags from posts matching a glob */
  def buildTags(glob: String, capturePattern: String): IO[Tags] =
    for
      items <- loadAll(glob)
    yield Tags.build(items, capturePattern)

  /** Generate pages for each tag */
  def tagsRules(tags: Tags)(handler: (String, List[Item[String]]) => IO[Item[String]]): IO[Unit] =
    tags.tagMap.toList.traverse_ { case (tag, posts) =>
      val outPath = tags.tagUrl(tag).stripPrefix("/")
      for
        item <- handler(tag, posts)
        _ = compiledItems.update(outPath, item)
        _ <- writeOutput(outPath, item.body)
      yield ()
    }

  // --- Private helpers ---

  private def loadItem(relPath: String): IO[Item[String]] =
    val filePath = srcPath.resolve(relPath)
    for
      content <- IO.blocking(new String(Files.readAllBytes(filePath), StandardCharsets.UTF_8))
      parsed <- Metadata.parse(content)
    yield Item(relPath, parsed._2, parsed._1)

  private def listFiles(glob: String): IO[List[Path]] =
    IO.blocking {
      val matcher = FileSystems.getDefault.getPathMatcher(s"glob:$glob")
      if !Files.exists(srcPath) then Nil
      else
        Files.walk(srcPath)
          .iterator()
          .asScala
          .filter(Files.isRegularFile(_))
          .filter { p =>
            val rel = srcPath.relativize(p)
            matcher.matches(rel)
          }
          .toList
          .sorted
    }

  private def writeOutput(relPath: String, content: String): IO[Unit] =
    IO.blocking {
      val target = outPath.resolve(relPath)
      Files.createDirectories(target.getParent)
      Files.write(target, content.getBytes(StandardCharsets.UTF_8))
      ()
    }

  /** Write binary file (for copy compiler) */
  def copyFile(relPath: String): IO[Unit] =
    IO.blocking {
      val source = srcPath.resolve(relPath)
      val target = outPath.resolve(relPath)
      Files.createDirectories(target.getParent)
      Files.copy(source, target, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
      ()
    }
