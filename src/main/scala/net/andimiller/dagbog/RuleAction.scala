package net.andimiller.dagbog

import cats.effect.IO

sealed trait RuleAction
object RuleAction:
  case class Match(
      glob: String,
      route: Route,
      compiler: Compiler[String, String],
      templates: List[String],
      ctxFactory: Map[String, Any] => Context,
      binaries: Set[String]
  ) extends RuleAction

  case class MatchWith(
      glob: String,
      route: Route,
      binaries: Set[String],
      runner: SiteRuntime => IO[Unit]
  ) extends RuleAction

  case class Create(
      path: String,
      factory: Map[String, Any] => IO[Item[String]]
  ) extends RuleAction

  case class LoadAll(glob: String) extends RuleAction

  case class BuildTags(glob: String, capturePattern: String) extends RuleAction

  case class CreateTagPages(
      tagsRef: String,
      handler: (Tags, String, List[Item[String]]) => IO[Item[String]]
  ) extends RuleAction

  case class CreatePages(
      factory: Map[String, Any] => IO[List[(String, Item[String])]]
  ) extends RuleAction
