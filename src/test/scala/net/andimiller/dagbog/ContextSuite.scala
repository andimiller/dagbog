package net.andimiller.dagbog

import cats.effect.IO
import munit.CatsEffectSuite

class ContextSuite extends CatsEffectSuite:

  val emptyItem: Item[String] = Item("test.html", "body content", Metadata.empty)

  test("const context returns value for matching key") {
    val ctx = Context.const("title", "Hello")
    ctx.lookup("title", emptyItem).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("Hello")))
    }
  }

  test("const context returns None for non-matching key") {
    val ctx = Context.const("title", "Hello")
    ctx.lookup("other", emptyItem).map { result =>
      assertEquals(result, None)
    }
  }

  test("default context provides body") {
    Context.default.lookup("body", emptyItem).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("body content")))
    }
  }

  test("default context provides url from identifier") {
    val item = Item("posts/test.html", "", Metadata.empty)
    Context.default.lookup("url", item).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("/posts/test.html")))
    }
  }

  test("default context provides metadata fields") {
    val meta = Metadata(Map("title" -> MetaValue.Str("My Post")))
    val item = Item("test.html", "", meta)
    Context.default.lookup("title", item).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("My Post")))
    }
  }

  test("context monoid combines left-first") {
    val ctx1     = Context.const("title", "From Left")
    val ctx2     = Context.const("title", "From Right")
    val combined = ctx1 |+| ctx2
    combined.lookup("title", emptyItem).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("From Left")))
    }
  }

  test("context monoid falls through to right") {
    val ctx1     = Context.const("title", "Title")
    val ctx2     = Context.const("name", "Name")
    val combined = ctx1 |+| ctx2
    combined.lookup("name", emptyItem).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("Name")))
    }
  }

  test("dateFromFilename extracts date") {
    val item = Item("posts/2023-03-28-my-post.html", "", Metadata.empty)
    val ctx  = Context.dateFromFilename("date", "yyyy-MM-dd")
    ctx.lookup("date", item).map { result =>
      assertEquals(result, Some(ContextValue.StringVal("2023-03-28")))
    }
  }

  test("dateFromFilename returns None for non-matching filename") {
    val item = Item("posts/my-post.html", "", Metadata.empty)
    val ctx  = Context.dateFromFilename("date", "yyyy-MM-dd")
    ctx.lookup("date", item).map { result =>
      assertEquals(result, None)
    }
  }

  test("dateFromFilename returns None for wrong key") {
    val item = Item("posts/2023-03-28-my-post.html", "", Metadata.empty)
    val ctx  = Context.dateFromFilename("date", "yyyy-MM-dd")
    ctx.lookup("other", item).map { result =>
      assertEquals(result, None)
    }
  }

  test("list context provides ListVal") {
    val posts = List(
      Item("a.html", "A", Metadata.empty),
      Item("b.html", "B", Metadata.empty)
    )
    val ctx   = Context.list("posts", Context.default, posts)
    ctx.lookup("posts", emptyItem).map {
      case Some(ContextValue.ListVal(items, _)) =>
        assertEquals(items.length, 2)
      case other                                => fail(s"Expected ListVal, got $other")
    }
  }

  test("constBool context") {
    val ctx = Context.constBool("draft", true)
    ctx.lookup("draft", emptyItem).map { result =>
      assertEquals(result, Some(ContextValue.BoolVal(true)))
    }
  }

  test("tags field renders HTML links") {
    val meta = Metadata(Map("tags" -> MetaValue.Str("scala, cats")))
    val item = Item("test.html", "", meta)
    val tags = Tags(Map("scala" -> Nil, "cats" -> Nil), "tags/*.html")
    val ctx  = Context.tagsField("tags", tags)
    ctx.lookup("tags", item).map {
      case Some(ContextValue.StringVal(html)) =>
        assert(html.contains("""<a title="All pages tagged 'scala'."""), s"Got: $html")
        assert(html.contains("""href="/tags/scala.html"""), s"Got: $html")
        assert(html.contains("""<a title="All pages tagged 'cats'."""), s"Got: $html")
      case other                              => fail(s"Expected StringVal with HTML links, got $other")
    }
  }
