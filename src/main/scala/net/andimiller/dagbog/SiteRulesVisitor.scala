package net.andimiller.dagbog

import cats.effect.IO
import net.andimiller.hedgehogs.dag.visitor.SimpleDagVisitor
import org.typelevel.log4cats.Logger

class SiteRulesVisitor(runtime: SiteRuntime, logger: Logger[IO]) extends SimpleDagVisitor[IO, String, RuleAction, Any, Unit]:

  given SiteEnv = runtime.siteEnv

  def run(id: String, node: RuleAction, inputs: Map[String, Any]): IO[Any] =
    val label = SiteRules.actionLabel(node)
    logger.info(s"Starting $label") >>
      runAction(node, inputs)
        .flatTap(_ => logger.info(s"Finished $label"))

  private def runAction(node: RuleAction, inputs: Map[String, Any]): IO[Any] =
    node match
      case RuleAction.Match(glob, route, compiler, templates, ctxFactory, _) =>
        val ctx          = ctxFactory(inputs)
        val fullCompiler = templates.foldLeft(compiler)((c, t) => c.applyTemplate(t, ctx))
        runtime.runMatch(glob, route, fullCompiler)

      case RuleAction.MatchWith(_, _, _, runner) =>
        runner(runtime)

      case RuleAction.Create(path, factory) =>
        factory(inputs).flatMap { item =>
          runtime.runCreate(path, IO.pure(item))
        }

      case RuleAction.LoadAll(glob) =>
        runtime.runLoadAll(glob)

      case RuleAction.BuildTags(glob, capturePattern) =>
        runtime.runBuildTags(glob, capturePattern)

      case RuleAction.CreateTagPages(tagsRef, handler) =>
        val tags         = inputs(tagsRef).asInstanceOf[Tags]
        val routedItems  = (inputs - tagsRef).values.toList
          .flatMap(_.asInstanceOf[List[Item[String]]])
        val lookup       = routedItems.map(i => i.sourceIdentifier.getOrElse(i.identifier) -> i).toMap
        val remappedTags = tags.remap(lookup)
        runtime.runCreateTagPages(remappedTags, (tag, posts) => handler(remappedTags, tag, posts))

      case RuleAction.CreatePages(factory) =>
        factory(inputs).flatMap(runtime.runCreatePages)
