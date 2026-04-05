package net.andimiller.dagbog

import java.time.LocalDate
import java.time.format.DateTimeFormatter
import scala.util.Try

/** Shared utility for extracting a LocalDate from an Item by trying the filename pattern first, then metadata fields. */
object ItemDate:

  val defaultFormats: List[DateTimeFormatter] = List(
    DateTimeFormatter.ISO_LOCAL_DATE,
    DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss"),
    DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm"),
    DateTimeFormatter.ofPattern("MMMM d, yyyy"),
    DateTimeFormatter.ofPattern("MMM d, yyyy"),
    DateTimeFormatter.ofPattern("dd/MM/yyyy")
  )

  private val filenameDatePattern = """^(\d{4}-\d{2}-\d{2})-.*""".r

  /** Extract a date from the item's filename (e.g. 2023-03-28-my-post.html) */
  def fromFilename(item: Item[String]): Option[LocalDate] =
    val filename = item.identifier.split('/').last
    filename match
      case filenameDatePattern(dateStr) =>
        Try(LocalDate.parse(dateStr, DateTimeFormatter.ISO_LOCAL_DATE)).toOption
      case _                            => None

  /** Extract a date from the item's metadata, trying the given fields and formats in order */
  def fromMetadata(
      item: Item[String],
      fields: List[String] = List("date", "published"),
      formats: List[DateTimeFormatter] = defaultFormats
  ): Option[LocalDate] =
    fields.iterator
      .flatMap(f => item.metadata.getString(f))
      .flatMap { dateStr =>
        formats.iterator.flatMap(fmt => Try(LocalDate.parse(dateStr.trim, fmt)).toOption)
      }
      .nextOption()

  /** Extract a date from an item: tries filename first, then metadata fallback */
  def extract(item: Item[String]): Option[LocalDate] =
    fromFilename(item).orElse(fromMetadata(item))
