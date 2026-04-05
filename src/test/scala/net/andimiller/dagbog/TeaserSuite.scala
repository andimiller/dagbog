package net.andimiller.dagbog

import cats.effect.IO
import munit.{CatsEffectSuite, FunSuite}

class TeaserSuite extends FunSuite:

  test("extract returns content between start and end markers") {
    val content = "Intro\n<!--start-teaser-->\nThis is the teaser.\n<!--end-teaser-->\nRest."
    assertEquals(Teaser.extract(content), Some("This is the teaser."))
  }

  test("extract returns None when markers are absent") {
    val content = "No markers here."
    assertEquals(Teaser.extract(content), None)
  }

  test("extract returns None when only start marker present") {
    val content = "Before\n<!--start-teaser-->\nTeaser but no end."
    assertEquals(Teaser.extract(content), None)
  }

  test("extract returns None when only end marker present") {
    val content = "Before\n<!--end-teaser-->\nAfter."
    assertEquals(Teaser.extract(content), None)
  }

  test("extract handles multiline teaser content") {
    val content = "<!--start-teaser-->\nLine one.\n\nLine two.\n<!--end-teaser-->"
    assertEquals(Teaser.extract(content), Some("Line one.\n\nLine two."))
  }

  test("extract works with HTML content (post-pandoc)") {
    val content = "<p>Intro</p>\n<!--start-teaser-->\n<p>Teaser paragraph.</p>\n<!--end-teaser-->\n<p>Rest.</p>"
    assertEquals(Teaser.extract(content), Some("<p>Teaser paragraph.</p>"))
  }

class TeaserContextSuite extends CatsEffectSuite:

  test("teaserField extracts teaser from HTML body with comment markers") {
    val body = "<p>Intro</p>\n<!--start-teaser-->\n<p>Teaser content.</p>\n<!--end-teaser-->\n<p>Rest.</p>"
    val item = Item("test.html", body, Metadata.empty)
    val ctx  = Context.teaserField("teaser")
    ctx.lookup("teaser", item).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("<p>Teaser content.</p>")))
    }
  }

  test("teaserField returns None when no markers in body") {
    val item = Item("test.html", "<p>Full body content.</p>", Metadata.empty)
    val ctx  = Context.teaserField("teaser")
    ctx.lookup("teaser", item).map { result =>
      assertEquals(result, None)
    }
  }

  test("teaserField returns None for non-matching key") {
    val item = Item("test.html", "body", Metadata.empty)
    val ctx  = Context.teaserField("teaser")
    ctx.lookup("other", item).map { result =>
      assertEquals(result, None)
    }
  }
