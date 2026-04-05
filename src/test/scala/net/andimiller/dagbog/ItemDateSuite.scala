package net.andimiller.dagbog

import munit.FunSuite
import java.time.LocalDate

class ItemDateSuite extends FunSuite:

  test("fromFilename extracts date from YYYY-MM-DD-slug pattern") {
    val item = Item("posts/2023-03-28-my-post.html", "", Metadata.empty)
    assertEquals(ItemDate.fromFilename(item), Some(LocalDate.of(2023, 3, 28)))
  }

  test("fromFilename works with nested paths") {
    val item = Item("blog/posts/2024-01-15-hello-world.md", "", Metadata.empty)
    assertEquals(ItemDate.fromFilename(item), Some(LocalDate.of(2024, 1, 15)))
  }

  test("fromFilename returns None for filenames without date prefix") {
    val item = Item("posts/my-post.html", "", Metadata.empty)
    assertEquals(ItemDate.fromFilename(item), None)
  }

  test("fromMetadata extracts date from 'date' field") {
    val meta = Metadata(Map("date" -> MetaValue.Str("2023-06-15")))
    val item = Item("test.html", "", meta)
    assertEquals(ItemDate.fromMetadata(item), Some(LocalDate.of(2023, 6, 15)))
  }

  test("fromMetadata extracts date from 'published' field") {
    val meta = Metadata(Map("published" -> MetaValue.Str("2023-06-15")))
    val item = Item("test.html", "", meta)
    assertEquals(ItemDate.fromMetadata(item), Some(LocalDate.of(2023, 6, 15)))
  }

  test("fromMetadata prefers 'date' over 'published'") {
    val meta = Metadata(Map("date" -> MetaValue.Str("2023-01-01"), "published" -> MetaValue.Str("2023-06-15")))
    val item = Item("test.html", "", meta)
    assertEquals(ItemDate.fromMetadata(item), Some(LocalDate.of(2023, 1, 1)))
  }

  test("fromMetadata handles datetime format") {
    val meta = Metadata(Map("date" -> MetaValue.Str("2023-06-15 14:30:00")))
    val item = Item("test.html", "", meta)
    assertEquals(ItemDate.fromMetadata(item), Some(LocalDate.of(2023, 6, 15)))
  }

  test("fromMetadata returns None when no date fields present") {
    val item = Item("test.html", "", Metadata.empty)
    assertEquals(ItemDate.fromMetadata(item), None)
  }

  test("extract prefers filename over metadata") {
    val meta = Metadata(Map("date" -> MetaValue.Str("2020-01-01")))
    val item = Item("posts/2023-03-28-my-post.html", "", meta)
    assertEquals(ItemDate.extract(item), Some(LocalDate.of(2023, 3, 28)))
  }

  test("extract falls back to metadata when filename has no date") {
    val meta = Metadata(Map("date" -> MetaValue.Str("2023-06-15")))
    val item = Item("posts/my-post.html", "", meta)
    assertEquals(ItemDate.extract(item), Some(LocalDate.of(2023, 6, 15)))
  }

  test("extract returns None when neither filename nor metadata has a date") {
    val item = Item("posts/my-post.html", "", Metadata.empty)
    assertEquals(ItemDate.extract(item), None)
  }
