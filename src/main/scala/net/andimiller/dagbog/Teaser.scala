package net.andimiller.dagbog

/** Teaser/excerpt support using `<!--start-teaser-->` / `<!--end-teaser-->` HTML comment markers.
  *
  * Since pandoc passes HTML comments through unchanged and browsers don't render them, the markers work in both raw markdown and compiled
  * HTML. The teaser is extracted directly from the compiled HTML body — no separate compiler step needed.
  */
object Teaser:
  val startMarker = "<!--start-teaser-->"
  val endMarker   = "<!--end-teaser-->"

  /** Extract content between the start and end markers. Returns None if markers are absent. */
  def extract(content: String): Option[String] =
    val startIdx = content.indexOf(startMarker)
    val endIdx   = content.indexOf(endMarker)
    if startIdx < 0 || endIdx < 0 || endIdx <= startIdx then None
    else Some(content.substring(startIdx + startMarker.length, endIdx).trim)
