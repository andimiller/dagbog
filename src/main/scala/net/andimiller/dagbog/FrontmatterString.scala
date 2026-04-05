package net.andimiller.dagbog

/** Text content with YAML frontmatter preserved. Unlike `String` (which is body-only after frontmatter stripping), this retains the full
  * file content so tools like pandoc can access metadata variables.
  */
object FrontmatterString:
  opaque type FrontmatterString = String
  def apply(s: String): FrontmatterString                   = s
  extension (d: FrontmatterString) def value: String        = d
  given CanEqual[FrontmatterString, FrontmatterString]      = CanEqual.derived

export FrontmatterString.FrontmatterString
