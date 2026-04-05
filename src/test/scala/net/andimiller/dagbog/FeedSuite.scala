package net.andimiller.dagbog

import munit.FunSuite

class FeedSuite extends FunSuite:

  val feedConfig = FeedConfiguration(
    title = "Test Blog",
    description = "A test blog",
    authorName = "Test Author",
    authorEmail = "test@example.com",
    root = "https://example.com"
  )

  val post1 = Item(
    "posts/2023-01-15-first.html",
    "<p>First post content</p>",
    Metadata(Map("title" -> MetaValue.Str("First Post")))
  )

  val post2 = Item(
    "posts/2023-06-20-second.html",
    "<p>Second post content</p>",
    Metadata(Map("title" -> MetaValue.Str("Second Post")))
  )

  test("renderAtom produces valid Atom XML") {
    val xml = Feed.renderAtom(feedConfig, List(post1, post2), "atom.xml")
    assertEquals(xml.label, "feed")
    assertEquals((xml \ "title").text, "Test Blog")
    assertEquals((xml \ "author" \ "name").text, "Test Author")
    assertEquals((xml \ "author" \ "email").text, "test@example.com")
  }

  test("renderAtom includes entries for each item") {
    val xml     = Feed.renderAtom(feedConfig, List(post1, post2), "atom.xml")
    val entries = xml \ "entry"
    assertEquals(entries.length, 2)
  }

  test("renderAtom entry has correct title") {
    val xml   = Feed.renderAtom(feedConfig, List(post1), "atom.xml")
    val entry = (xml \ "entry").head
    assertEquals((entry \ "title").text, "First Post")
  }

  test("renderAtom entry has correct link") {
    val xml   = Feed.renderAtom(feedConfig, List(post1), "atom.xml")
    val entry = (xml \ "entry").head
    val href  = (entry \ "link" \ "@href").text
    assertEquals(href, "https://example.com/posts/2023-01-15-first.html")
  }

  test("renderAtom entry has content") {
    val xml   = Feed.renderAtom(feedConfig, List(post1), "atom.xml")
    val entry = (xml \ "entry").head
    assert((entry \ "content").text.contains("First post content"))
  }

  test("renderAtom self link points to feed") {
    val xml      = Feed.renderAtom(feedConfig, List(post1), "atom.xml")
    val selfLink = (xml \ "link").filter(n => (n \ "@rel").text == "self")
    assertEquals((selfLink \ "@href").text, "https://example.com/atom.xml")
  }

  test("renderRss produces valid RSS XML") {
    val xml = Feed.renderRss(feedConfig, List(post1, post2), "rss.xml")
    assertEquals(xml.label, "rss")
    assertEquals((xml \ "@version").text, "2.0")
    assertEquals((xml \ "channel" \ "title").text, "Test Blog")
    assertEquals((xml \ "channel" \ "description").text, "A test blog")
  }

  test("renderRss includes items") {
    val xml   = Feed.renderRss(feedConfig, List(post1, post2), "rss.xml")
    val items = xml \ "channel" \ "item"
    assertEquals(items.length, 2)
  }

  test("renderRss item has correct title and link") {
    val xml     = Feed.renderRss(feedConfig, List(post1), "rss.xml")
    val rssItem = (xml \ "channel" \ "item").head
    assertEquals((rssItem \ "title").text, "First Post")
    assertEquals((rssItem \ "link").text, "https://example.com/posts/2023-01-15-first.html")
  }

  test("renderAtom handles empty items list") {
    val xml = Feed.renderAtom(feedConfig, Nil, "atom.xml")
    assertEquals((xml \ "entry").length, 0)
  }

  test("renderRss handles empty items list") {
    val xml = Feed.renderRss(feedConfig, Nil, "rss.xml")
    assertEquals((xml \ "channel" \ "item").length, 0)
  }

  test("renderAtom uses metadata title, falls back to identifier") {
    val noTitle = Item("posts/2023-01-01-no-title.html", "body", Metadata.empty)
    val xml     = Feed.renderAtom(feedConfig, List(noTitle), "atom.xml")
    val entry   = (xml \ "entry").head
    assertEquals((entry \ "title").text, "posts/2023-01-01-no-title.html")
  }
