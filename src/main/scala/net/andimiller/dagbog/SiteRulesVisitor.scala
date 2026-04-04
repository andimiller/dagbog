package net.andimiller.dagbog

import cats.effect.IO
import net.andimiller.hedgehogs.dag.visitor.SimpleDagVisitor

class SiteRulesVisitor(runtime: SiteRuntime) extends SimpleDagVisitor[IO, String, RuleAction, Any, Unit]:

  given SiteEnv = runtime.siteEnv

  def run(id: String, node: RuleAction, inputs: Map[String, Any]): IO[Any] =
    node match
      case RuleAction.Match(glob, route, compiler, templates, ctxFactory, _) =>
        val ctx          = ctxFactory(inputs)
        val fullCompiler = templates.foldLeft(compiler)((c, t) => c.applyTemplate(t, ctx))
        runtime.runMatch(glob, route, fullCompiler)

      case RuleAction.Create(path, factory) =>
        factory(inputs).flatMap { item =>
          runtime.runCreate(path, IO.pure(item))
        }

      case RuleAction.LoadAll(glob) =>
        runtime.runLoadAll(glob)

      case RuleAction.BuildTags(glob, capturePattern) =>
        runtime.runBuildTags(glob, capturePattern)

      case RuleAction.TagsRules(handler) =>
        val tags = inputs.values.head.asInstanceOf[Tags]
        runtime.runTagsRules(tags, (tag, posts) => handler(tags, tag, posts))
