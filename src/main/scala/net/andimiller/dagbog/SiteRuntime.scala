package net.andimiller.dagbog

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import fs2.{Chunk, Stream, text}
import fs2.io.file.{Files, Path}

class SiteRuntime private (
    val srcPath: Path,
    val outPath: Path,
    templateCache: Ref[IO, Map[String, List[TemplateExpr]]],
    compiledItems: Ref[IO, Map[String, Item[String]]],
    outputClaims: Ref[IO, Map[String, String]],
    templateFunctions: TemplateFunctions
):
  private val files = Files[IO]

  val siteEnv: SiteEnv = new SiteEnv:
    def sourceDir: Path                                    = srcPath
    def outputDir: Path                                    = outPath
    def loadTemplate(path: String): IO[List[TemplateExpr]] =
      SiteRuntime.this.loadTemplate(path)
    override def functions: TemplateFunctions               = templateFunctions

  private def loadTemplate(path: String): IO[List[TemplateExpr]] =
    templateCache.get.flatMap(_.get(path) match
      case Some(exprs) => IO.pure(exprs)
      case None        =>
        val tmplPath = srcPath / path
        for
          content <- files.readUtf8(tmplPath).compile.string
          exprs   <- IO.fromEither(Template.parse(content).left.map(e => new RuntimeException(e)))
          _       <- templateCache.update(_ + (path -> exprs))
        yield exprs
    )

  private def loadItem(relPath: String): IO[Item[String]] =
    loadItemWith[String](relPath)

  private[dagbog] def loadItemWith[T](relPath: String)(using reader: ItemReader[T]): IO[Item[T]] =
    val filePath = srcPath / relPath
    reader.read(filePath)(using files).map { case (meta, body) => Item(relPath, body, meta) }

  private def listFiles(glob: String): IO[List[Path]] =
    val (dir, pattern) = glob.lastIndexOf('/') match
      case -1  => (srcPath, glob)
      case idx => (srcPath / glob.substring(0, idx), glob.substring(idx + 1))
    files
      .exists(dir)
      .flatMap:
        case false => IO.pure(Nil)
        case true  =>
          files
            .list(dir, pattern)
            .evalFilter(files.isRegularFile(_))
            .compile
            .toList
            .map(_.sortBy(_.toString))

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
    writeOutputWith[String](relPath, content)

  private[dagbog] def writeOutputWith[T](relPath: String, content: T)(using writer: ItemWriter[T]): IO[Unit] =
    val target = outPath / relPath
    writer.write(target, content)(using files)

  private def getOrLoadItem(relPath: String): IO[Item[String]] =
    compiledItems.get.map(_.get(relPath)).flatMap {
      case Some(item) => IO.pure(item)
      case None       => loadItem(relPath)
    }

  private def storeItem(key: String, item: Item[String]): IO[Unit] =
    compiledItems.update(_ + (key -> item))

  def runMatch(glob: String, route: Route, compiler: Compiler[String, String]): IO[List[Item[String]]] =
    val rule = s"match($glob)"
    for
      matched <- listFiles(glob)
      items   <- matched.parTraverse { file =>
                   val relPath    = srcPath.relativize(file).toString
                   val outRelPath = route(relPath)
                   for
                     item     <- loadItem(relPath)
                     compiled <- compiler.run(item)
                     routed    = compiled.copy(identifier = outRelPath, sourceIdentifier = Some(relPath))
                     _        <- storeItem(relPath, routed)
                     _        <- claimOutput(outRelPath, rule)
                     _        <- writeOutput(outRelPath, routed.body)
                   yield routed
                 }
    yield items

  def runMatchWith[I, O](glob: String, route: Route, compiler: Compiler[I, O])(using ItemReader[I], ItemWriter[O]): IO[Unit] =
    val rule = s"matchWith($glob)"
    for
      matched <- listFiles(glob)
      _       <- matched.parTraverse { file =>
                   val relPath    = srcPath.relativize(file).toString
                   val outRelPath = route(relPath)
                   for
                     item     <- loadItemWith[I](relPath)
                     compiled <- compiler.run(item)
                     routed    = compiled.copy(identifier = outRelPath, sourceIdentifier = Some(relPath))
                     _        <- claimOutput(outRelPath, rule)
                     _        <- writeOutputWith[O](outRelPath, routed.body)
                   yield ()
                 }
    yield ()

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
      matched <- listFiles(glob)
      items   <- matched.traverse { file =>
                   val relPath = srcPath.relativize(file).toString
                   getOrLoadItem(relPath)
                 }
    yield items

  def runBuildTags(glob: String, capturePattern: String): IO[Tags] =
    for
      matched <- listFiles(glob)
      items   <- matched.traverse { file =>
                   val relPath = srcPath.relativize(file).toString
                   getOrLoadItem(relPath)
                 }
    yield Tags.build(items, capturePattern)

  def runCreateTagPages(tags: Tags, handler: (String, List[Item[String]]) => IO[Item[String]]): IO[Unit] =
    tags.tagMap.toList.traverse_ { case (tag, posts) =>
      val outRelPath = tags.tagUrl(tag).stripPrefix("/")
      val rule       = s"createTagPages(${tags.capturePattern})"
      for
        item <- handler(tag, posts)
        _    <- storeItem(outRelPath, item)
        _    <- claimOutput(outRelPath, rule)
        _    <- writeOutput(outRelPath, item.body)
      yield ()
    }

  def runCreatePages(pages: List[(String, Item[String])]): IO[Unit] =
    pages.traverse_ { case (path, item) =>
      val rule = s"createPages($path)"
      for
        _ <- storeItem(path, item)
        _ <- claimOutput(path, rule)
        _ <- writeOutput(path, item.body)
      yield ()
    }

object SiteRuntime:
  def create(srcPath: Path, outPath: Path, functions: TemplateFunctions = Map.empty): IO[SiteRuntime] =
    for
      tc <- Ref.of[IO, Map[String, List[TemplateExpr]]](Map.empty)
      ci <- Ref.of[IO, Map[String, Item[String]]](Map.empty)
      oc <- Ref.of[IO, Map[String, String]](Map.empty)
    yield new SiteRuntime(srcPath, outPath, tc, ci, oc, functions)
