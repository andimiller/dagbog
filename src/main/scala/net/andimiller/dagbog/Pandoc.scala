package net.andimiller.dagbog

object Pandoc:
  case class Options(
      from: String = "markdown+pipe_tables+yaml_metadata_block",
      to: String = "html",
      filters: List[String] = Nil,
      jsonFilters: List[String] = Nil,
      extraArgs: List[String] = Nil
  )

  val defaultOptions: Options = Options()
