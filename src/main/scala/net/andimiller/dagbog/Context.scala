package net.andimiller.dagbog

import cats.effect.IO
import cats.Monoid
import java.time.LocalDate
import java.time.format.DateTimeFormatter

enum ContextValue:
  case StringVal(value: String)
  case ListVal(items: List[Item[String]], itemCtx: Context)
  case BoolVal(value: Boolean)

trait Context:
  def lookup(key: String, item: Item[String]): IO[Option[ContextValue]]

object Context:
  /** Monoid that tries the left context first, then falls back to the right */
  given Monoid[Context] with
    def empty: Context = new Context:
      def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] = IO.pure(None)

    def combine(x: Context, y: Context): Context = new Context:
      def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] =
        x.lookup(key, item)
          .flatMap:
            case some @ Some(_) => IO.pure(some)
            case None           => y.lookup(key, item)

  extension (ctx: Context) def |+|(other: Context): Context = Monoid[Context].combine(ctx, other)

  /** A constant string field */
  def const(key: String, value: String): Context = new Context:
    def lookup(k: String, item: Item[String]): IO[Option[ContextValue]] =
      IO.pure(if k == key then Some(ContextValue.StringVal(value)) else None)

  /** A constant boolean field */
  def constBool(key: String, value: Boolean): Context = new Context:
    def lookup(k: String, item: Item[String]): IO[Option[ContextValue]] =
      IO.pure(if k == key then Some(ContextValue.BoolVal(value)) else None)

  /** A list field for use with $for(key)$ */
  def list(key: String, itemCtx: Context, items: List[Item[String]]): Context = new Context:
    def lookup(k: String, item: Item[String]): IO[Option[ContextValue]] =
      IO.pure(if k == key then Some(ContextValue.ListVal(items, itemCtx)) else None)

  /** Default context: provides url, title, body, and all metadata fields from the item */
  val default: Context = new Context:
    def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] =
      key match
        case "body" => IO.pure(Some(ContextValue.StringVal(item.body)))
        case "url"  =>
          val url = "/" + item.identifier
          IO.pure(Some(ContextValue.StringVal(url)))
        case other  =>
          item.metadata.get(other) match
            case Some(MetaValue.Str(v))  => IO.pure(Some(ContextValue.StringVal(v)))
            case Some(MetaValue.Bool(v)) => IO.pure(Some(ContextValue.BoolVal(v)))
            case Some(MetaValue.Lst(vs)) => IO.pure(Some(ContextValue.StringVal(vs.mkString(", "))))
            case None                    => IO.pure(None)

  /** Extract date from filename pattern like 2023-03-28-post-name.md */
  def dateFromFilename(field: String, format: String): Context = new Context:
    def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] =
      if key != field then IO.pure(None)
      else
        val filename    = item.identifier.split('/').last
        val datePattern = """^(\d{4}-\d{2}-\d{2})-.*""".r
        filename match
          case datePattern(dateStr) =>
            val date      = LocalDate.parse(dateStr, DateTimeFormatter.ISO_LOCAL_DATE)
            val formatted = date.format(DateTimeFormatter.ofPattern(format))
            IO.pure(Some(ContextValue.StringVal(formatted)))
          case _                    =>
            IO.pure(None)

  /** Extract date from metadata fields only (tries "date", "published") */
  def dateFromMetadata(field: String, format: String): Context = new Context:
    def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] =
      if key != field then IO.pure(None)
      else
        ItemDate.fromMetadata(item) match
          case Some(date) =>
            val formatted = date.format(DateTimeFormatter.ofPattern(format))
            IO.pure(Some(ContextValue.StringVal(formatted)))
          case None       => IO.pure(None)

  /** Extract date from filename first, then metadata fallback. Recommended "batteries included" date context. */
  def dateField(field: String, format: String): Context = new Context:
    def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] =
      if key != field then IO.pure(None)
      else
        ItemDate.extract(item) match
          case Some(date) =>
            val formatted = date.format(DateTimeFormatter.ofPattern(format))
            IO.pure(Some(ContextValue.StringVal(formatted)))
          case None       => IO.pure(None)

  /** Tags field: renders tag links as HTML */
  def tagsField(field: String, tags: Tags): Context = new Context:
    def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] =
      if key != field then IO.pure(None)
      else
        item.metadata.getString("tags") match
          case Some(tagsStr) =>
            val tagList = tagsStr.split(",").map(_.trim).filter(_.nonEmpty).toList
            val links   = tagList.map { tag =>
              val url = tags.tagUrl(tag)
              s"""<a title="All pages tagged '$tag'." href="$url">$tag</a>"""
            }
            IO.pure(Some(ContextValue.StringVal(links.mkString(", "))))
          case None          => IO.pure(None)

  /** Teaser field: extracts the teaser directly from the item's HTML body using comment markers. Returns None if no teaser markers are
    * present.
    */
  def teaserField(field: String): Context = new Context:
    def lookup(key: String, item: Item[String]): IO[Option[ContextValue]] =
      if key != field then IO.pure(None)
      else
        Teaser.extract(item.body) match
          case Some(teaser) => IO.pure(Some(ContextValue.StringVal(teaser)))
          case None         => IO.pure(None)
