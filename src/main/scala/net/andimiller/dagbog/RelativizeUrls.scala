package net.andimiller.dagbog

object RelativizeUrls:
  /** Convert absolute URLs (starting with /) to relative URLs based on page depth.
    *
    * For a page at /posts/foo.html, depth is 1, so /css/dark.css becomes ../css/dark.css. For a page at /index.html, depth is 0, so
    * /css/dark.css becomes css/dark.css.
    */
  def relativize(html: String, pagePath: String): String =
    val depth  = pagePath.count(_ == '/') - (if pagePath.startsWith("/") then 1 else 0)
    val prefix = if depth <= 0 then "" else ("../" * depth)

    // Match href="/.." and src="/.."
    val pattern = """((?:href|src|content)\s*=\s*")(/[^"]*")""".r
    pattern.replaceAllIn(
      html,
      m => {
        val attr = m.group(1)
        val path = m.group(2).stripPrefix("/")
        s"$attr$prefix$path\""
      }
    )
