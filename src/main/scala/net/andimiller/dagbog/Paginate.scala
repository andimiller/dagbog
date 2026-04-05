package net.andimiller.dagbog

import cats.effect.IO

/** Information about a single page in a paginated sequence */
case class PageInfo(
    pageNumber: Int,
    totalPages: Int,
    pageUrl: String,
    items: List[Item[String]],
    firstPageUrl: String,
    lastPageUrl: String,
    previousPageUrl: Option[String],
    nextPageUrl: Option[String]
)

/** Pagination support for splitting item lists across multiple pages */
object Paginate:

  /** Split items into pages, returning a PageInfo for each page */
  def paginate(items: List[Item[String]], perPage: Int, makeUrl: Int => String): List[PageInfo] =
    if items.isEmpty then Nil
    else
      val pages      = items.grouped(perPage).toList
      val totalPages = pages.size
      val firstUrl   = makeUrl(1)
      val lastUrl    = makeUrl(totalPages)
      pages.zipWithIndex.map { case (pageItems, idx) =>
        val num = idx + 1
        PageInfo(
          pageNumber = num,
          totalPages = totalPages,
          pageUrl = makeUrl(num),
          items = pageItems,
          firstPageUrl = firstUrl,
          lastPageUrl = lastUrl,
          previousPageUrl = if num > 1 then Some(makeUrl(num - 1)) else None,
          nextPageUrl = if num < totalPages then Some(makeUrl(num + 1)) else None
        )
      }

  /** Build a Context for a page, providing pagination template variables */
  def pageContext(page: PageInfo, itemCtx: Context): Context =
    Context.const("pageNumber", page.pageNumber.toString)
      |+| Context.const("totalPages", page.totalPages.toString)
      |+| Context.const("firstPageUrl", "/" + page.firstPageUrl)
      |+| Context.const("lastPageUrl", "/" + page.lastPageUrl)
      |+| Context.constBool("hasPreviousPage", page.previousPageUrl.isDefined)
      |+| Context.constBool("hasNextPage", page.nextPageUrl.isDefined)
      |+| page.previousPageUrl.fold(Context.const("previousPageUrl", ""))(u => Context.const("previousPageUrl", "/" + u))
      |+| page.nextPageUrl.fold(Context.const("nextPageUrl", ""))(u => Context.const("nextPageUrl", "/" + u))
      |+| Context.list("items", itemCtx, page.items)
