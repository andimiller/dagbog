package genblog

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import java.nio.file.{Files, Path, FileSystems}
import java.nio.charset.StandardCharsets
import scala.jdk.CollectionConverters.*

class SiteRuntime private (
    val srcPath: Path,
    val outPath: Path,
    templateCache: Ref[IO, Map[String, List[TemplateExpr]]],
    compiledItems: Ref[IO, Map[String, Item[String]]],
    outputClaims: Ref[IO, Map[String, String]]
):
  val siteEnv: SiteEnv = new SiteEnv:
    def sourceDir: Path                                    = srcPath
    def outputDir: Path                                    = outPath
    def loadTemplate(path: String): IO[List[TemplateExpr]] =
      SiteRuntime.this.loadTemplate(path)

  private def loadTemplate(path: String): IO[List[TemplateExpr]] =
    templateCache.get.flatMap(_.get(path) match
      case Some(exprs) => IO.pure(exprs)
      case None        =>
        val tmplPath = srcPath.resolve(path)
        for
          content <- IO.blocking(new String(Files.readAllBytes(tmplPath), StandardCharsets.UTF_8))
          exprs   <- IO.fromEither(Template.parse(content).left.map(e => new RuntimeException(e)))
          _       <- templateCache.update(_ + (path -> exprs))
        yield exprs
    )

  private def loadItem(relPath: String): IO[Item[String]] =
    val filePath = srcPath.resolve(relPath)
    for
      content <- IO.blocking(new String(Files.readAllBytes(filePath), StandardCharsets.UTF_8))
      parsed  <- Metadata.parse(content)
    yield Item(relPath, parsed._2, parsed._1)

  private def listFiles(glob: String): IO[List[Path]] =
    IO.blocking {
      val matcher = FileSystems.getDefault.getPathMatcher(s"glob:$glob")
      if !Files.exists(srcPath) then Nil
      else
        Files
          .walk(srcPath)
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

  private def claimOutput(outRelPath: String, rule: String): IO[Unit] =
    outputClaims.modify { claims =>
      claims.get(outRelPath) match
        case Some(existingRule) =>
          (
            claims,
            IO.raiseError(
              new RuntimeException(
                s"Output path clash: '$outRelPath' claimed by both '$existingRule' and '$rule'"
              )
            )
          )
        case None               =>
          (claims + (outRelPath -> rule), IO.unit)
    }.flatten

  private def writeOutput(relPath: String, content: String): IO[Unit] =
    IO.blocking {
      val target = outPath.resolve(relPath)
      Files.createDirectories(target.getParent)
      Files.write(target, content.getBytes(StandardCharsets.UTF_8))
      ()
    }

  private def getOrLoadItem(relPath: String): IO[Item[String]] =
    compiledItems.get.map(_.get(relPath)).flatMap {
      case Some(item) => IO.pure(item)
      case None       => loadItem(relPath)
    }

  private def storeItem(key: String, item: Item[String]): IO[Unit] =
    compiledItems.update(_ + (key -> item))

  def runMatch(glob: String, route: Route, compiler: Compiler[String]): IO[List[Item[String]]] =
    val rule = s"match($glob)"
    for
      files <- listFiles(glob)
      items <- files.parTraverse { file =>
                 val relPath    = srcPath.relativize(file).toString
                 val outRelPath = route(relPath)
                 for
                   item     <- loadItem(relPath)
                   compiled <- compiler.run(item)
                   routed    = compiled.copy(identifier = outRelPath)
                   _        <- storeItem(relPath, routed)
                   _        <- claimOutput(outRelPath, rule)
                   _        <- writeOutput(outRelPath, routed.body)
                 yield routed
               }
    yield items

  def runCreate(path: String, body: IO[Item[String]]): IO[Unit] =
    val rule = s"create($path)"
    for
      item <- body
      _    <- storeItem(path, item)
      _    <- claimOutput(path, rule)
      _    <- writeOutput(path, item.body)
    yield ()

  def runLoadAll(glob: String): IO[List[Item[String]]] =
    for
      files <- listFiles(glob)
      items <- files.traverse { file =>
                 val relPath = srcPath.relativize(file).toString
                 getOrLoadItem(relPath)
               }
    yield items

  def runBuildTags(glob: String, capturePattern: String): IO[Tags] =
    for
      files <- listFiles(glob)
      items <- files.traverse { file =>
                 val relPath = srcPath.relativize(file).toString
                 getOrLoadItem(relPath)
               }
    yield Tags.build(items, capturePattern)

  def runTagsRules(tags: Tags, handler: (String, List[Item[String]]) => IO[Item[String]]): IO[Unit] =
    tags.tagMap.toList.traverse_ { case (tag, posts) =>
      val outRelPath = tags.tagUrl(tag).stripPrefix("/")
      val rule       = s"tagsRules(${tags.capturePattern})"
      for
        item <- handler(tag, posts)
        _    <- storeItem(outRelPath, item)
        _    <- claimOutput(outRelPath, rule)
        _    <- writeOutput(outRelPath, item.body)
      yield ()
    }

object SiteRuntime:
  def create(srcPath: Path, outPath: Path): IO[SiteRuntime] =
    for
      tc <- Ref.of[IO, Map[String, List[TemplateExpr]]](Map.empty)
      ci <- Ref.of[IO, Map[String, Item[String]]](Map.empty)
      oc <- Ref.of[IO, Map[String, String]](Map.empty)
    yield new SiteRuntime(srcPath, outPath, tc, ci, oc)
