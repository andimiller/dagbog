package net.andimiller.dagbog

import cats.effect.IO
import munit.{CatsEffectSuite, FunSuite}

class PaginateSuite extends FunSuite:

  private def makeItems(n: Int): List[Item[String]] =
    (1 to n).map(i => Item(s"posts/$i.html", s"body $i", Metadata.empty)).toList

  private def makeUrl(n: Int): String = s"posts/page/$n/index.html"

  test("paginate splits items into pages of correct size") {
    val items = makeItems(25)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assertEquals(pages.length, 3)
    assertEquals(pages(0).items.length, 10)
    assertEquals(pages(1).items.length, 10)
    assertEquals(pages(2).items.length, 5)
  }

  test("paginate returns empty for empty input") {
    val pages = Paginate.paginate(Nil, 10, makeUrl)
    assertEquals(pages, Nil)
  }

  test("paginate single page has no prev/next") {
    val items = makeItems(5)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assertEquals(pages.length, 1)
    assertEquals(pages.head.previousPageUrl, None)
    assertEquals(pages.head.nextPageUrl, None)
  }

  test("paginate first page has next but no prev") {
    val items = makeItems(15)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assertEquals(pages(0).previousPageUrl, None)
    assertEquals(pages(0).nextPageUrl, Some("posts/page/2/index.html"))
  }

  test("paginate last page has prev but no next") {
    val items = makeItems(15)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assertEquals(pages(1).previousPageUrl, Some("posts/page/1/index.html"))
    assertEquals(pages(1).nextPageUrl, None)
  }

  test("paginate middle page has both prev and next") {
    val items = makeItems(30)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assertEquals(pages(1).previousPageUrl, Some("posts/page/1/index.html"))
    assertEquals(pages(1).nextPageUrl, Some("posts/page/3/index.html"))
  }

  test("paginate sets correct page numbers") {
    val items = makeItems(25)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assertEquals(pages.map(_.pageNumber), List(1, 2, 3))
    assert(pages.forall(_.totalPages == 3))
  }

  test("paginate sets correct first and last page URLs") {
    val items = makeItems(25)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assert(pages.forall(_.firstPageUrl == "posts/page/1/index.html"))
    assert(pages.forall(_.lastPageUrl == "posts/page/3/index.html"))
  }

  test("paginate page URLs match makeUrl") {
    val items = makeItems(25)
    val pages = Paginate.paginate(items, 10, makeUrl)
    assertEquals(pages.map(_.pageUrl), List("posts/page/1/index.html", "posts/page/2/index.html", "posts/page/3/index.html"))
  }

class PaginateContextSuite extends CatsEffectSuite:

  test("pageContext provides pagination variables") {
    val items = (1 to 3).map(i => Item(s"$i.html", s"body $i", Metadata.empty)).toList
    val page  = PageInfo(
      pageNumber = 2,
      totalPages = 3,
      pageUrl = "page/2/index.html",
      items = items,
      firstPageUrl = "page/1/index.html",
      lastPageUrl = "page/3/index.html",
      previousPageUrl = Some("page/1/index.html"),
      nextPageUrl = Some("page/3/index.html")
    )
    val ctx   = Paginate.pageContext(page, Context.default)
    val item  = Item("page/2/index.html", "", Metadata.empty)
    for
      pn <- ctx.lookup("pageNumber", item)
      tp <- ctx.lookup("totalPages", item)
      hp <- ctx.lookup("hasPreviousPage", item)
      hn <- ctx.lookup("hasNextPage", item)
      pp <- ctx.lookup("previousPageUrl", item)
      np <- ctx.lookup("nextPageUrl", item)
    yield
      assertEquals(pn, Some(ContextValue.StringVal("2")))
      assertEquals(tp, Some(ContextValue.StringVal("3")))
      assertEquals(hp, Some(ContextValue.BoolVal(true)))
      assertEquals(hn, Some(ContextValue.BoolVal(true)))
      assertEquals(pp, Some(ContextValue.StringVal("/page/1/index.html")))
      assertEquals(np, Some(ContextValue.StringVal("/page/3/index.html")))
  }

  test("pageContext provides items list") {
    val items = List(Item("a.html", "A", Metadata.empty))
    val page  = PageInfo(1, 1, "page/1/index.html", items, "page/1/index.html", "page/1/index.html", None, None)
    val ctx   = Paginate.pageContext(page, Context.default)
    val item  = Item("page/1/index.html", "", Metadata.empty)
    ctx.lookup("items", item).map {
      case Some(ContextValue.ListVal(is, _)) => assertEquals(is.length, 1)
      case other                             => fail(s"Expected ListVal, got $other")
    }
  }

  test("pageContext hasPreviousPage is false on first page") {
    val page = PageInfo(1, 2, "page/1/index.html", Nil, "page/1/index.html", "page/2/index.html", None, Some("page/2/index.html"))
    val ctx  = Paginate.pageContext(page, Context.default)
    val item = Item("page/1/index.html", "", Metadata.empty)
    ctx.lookup("hasPreviousPage", item).map { result =>
      assertEquals(result, Some(ContextValue.BoolVal(false)))
    }
  }
