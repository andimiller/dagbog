package net.andimiller.dagbog

object CssCompressor:
  /** Simple CSS minification: strip comments, collapse whitespace */
  def compress(css: String): String =
    css
      .replaceAll("""/\*[\s\S]*?\*/""", "")       // remove block comments
      .replaceAll("""\s+""", " ")                 // collapse whitespace
      .replaceAll("""\s*([{};:,>~+])\s*""", "$1") // remove space around punctuation
      .trim
