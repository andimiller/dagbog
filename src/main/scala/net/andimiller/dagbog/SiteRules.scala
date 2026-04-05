package net.andimiller.dagbog

import cats.{Monoid, Semigroup}
import cats.data.State
import cats.effect.IO
import cats.syntax.all.*
import net.andimiller.hedgehogs.DataGraph
import net.andimiller.hedgehogs.mermaid.Mermaid
import net.andimiller.hedgehogs.mermaid.Mermaid.{MermaidDirection, MermaidShape}

object SiteRules:

  opaque type Ref[A] = String

  type Builder[A] = State[BuilderState, A]

  private[dagbog] case class BuilderState(
      graph: DataGraph[String, RuleAction, Unit],
      counter: Int
  )

  private def nextId(prefix: String): Builder[String] =
    State { s =>
      val id = s"${prefix}_${s.counter}"
      (s.copy(counter = s.counter + 1), id)
    }

  private def addNode(id: String, action: RuleAction): Builder[Unit] =
    State.modify(s => s.copy(graph = s.graph.addNode(id, action)))

  private def addEdge(from: String, to: String): Builder[Unit] =
    State.modify(s => s.copy(graph = s.graph.addEdge(from, to, ())))

  // --- Smart constructors ---

  /** Match files with no dependencies */
  def match_(glob: String)(route: Route, compiler: Compiler[String, String]): Builder[Ref[List[Item[String]]]] =
    for
      id <- nextId("match")
      _  <- addNode(id, RuleAction.Match(glob, route, compiler, Nil, _ => Monoid[Context].empty, compiler.binaries))
    yield id

  /** Match files with a dependency */
  def match_[A](glob: String)(dep: Ref[A])(
      route: Route,
      compiler: Compiler[String, String],
      templates: List[String],
      ctxFactory: A => Context
  ): Builder[Ref[List[Item[String]]]] =
    for
      id <- nextId("match")
      _  <- addNode(
              id,
              RuleAction.Match(glob, route, compiler, templates, inputs => ctxFactory(inputs(dep).asInstanceOf[A]), compiler.binaries)
            )
      _  <- addEdge(dep, id)
    yield id

  /** Match files with custom reader/writer types */
  def matchWith[I, O](
      glob: String
  )(route: Route, compiler: Compiler[I, O])(using reader: ItemReader[I], writer: ItemWriter[O]): Builder[Ref[Unit]] =
    for
      id <- nextId("matchWith")
      _  <- addNode(id, RuleAction.MatchWith(glob, route, compiler.binaries, runtime => runtime.runMatchWith(glob, route, compiler)))
    yield id

  /** Build tag index from posts matching a glob */
  def buildTags(glob: String, capturePattern: String): Builder[Ref[Tags]] =
    for
      id <- nextId("buildTags")
      _  <- addNode(id, RuleAction.BuildTags(glob, capturePattern))
    yield id

  /** Generate tag pages, depends on buildTags result and optionally on match results */
  def createTagPages(tags: Ref[Tags])(matchResults: Ref[List[Item[String]]]*)(
      handler: (Tags, String, List[Item[String]]) => IO[Item[String]]
  ): Builder[Ref[Unit]] =
    for
      id <- nextId("createTagPages")
      _  <- addNode(id, RuleAction.CreateTagPages(tags, handler))
      _  <- addEdge(tags, id)
      _  <- matchResults.toList.traverse_(dep => addEdge(dep, id))
    yield id

  /** Load all items matching a glob (producer) */
  def loadAll(glob: String): Builder[Ref[List[Item[String]]]] =
    for
      id <- nextId("loadAll")
      _  <- addNode(id, RuleAction.LoadAll(glob))
    yield id

  /** Create a file with no dependencies */
  def create(path: String)(body: IO[Item[String]]): Builder[Ref[Unit]] =
    for
      id <- nextId("create")
      _  <- addNode(id, RuleAction.Create(path, _ => body))
    yield id

  /** Create a file with a dependency */
  def create[A](path: String)(dep: Ref[A])(
      factory: A => IO[Item[String]]
  ): Builder[Ref[Unit]] =
    for
      id <- nextId("create")
      _  <- addNode(id, RuleAction.Create(path, inputs => factory(inputs(dep).asInstanceOf[A])))
      _  <- addEdge(dep, id)
    yield id

  /** Create a file with multiple same-typed dependencies, combined via Semigroup */
  def create[A: Semigroup](path: String)(dep: Ref[A], moreDeps: Ref[A]*)(
      factory: A => IO[Item[String]]
  ): Builder[Ref[Unit]] =
    val allDeps = dep +: moreDeps
    for
      id <- nextId("create")
      _  <- addNode(
              id,
              RuleAction.Create(
                path,
                inputs =>
                  val combined = allDeps.map(d => inputs(d).asInstanceOf[A]).reduceLeft(Semigroup[A].combine)
                  factory(combined)
              )
            )
      _  <- allDeps.toList.traverse_(d => addEdge(d, id))
    yield id

  /** Create multiple pages with a single dependency */
  def createPages[A](dep: Ref[A])(
      factory: A => IO[List[(String, Item[String])]]
  ): Builder[Ref[Unit]] =
    for
      id <- nextId("createPages")
      _  <- addNode(id, RuleAction.CreatePages(inputs => factory(inputs(dep).asInstanceOf[A])))
      _  <- addEdge(dep, id)
    yield id

  /** Create multiple pages with multiple same-typed dependencies, combined via Semigroup */
  def createPages[A: Semigroup](dep: Ref[A], moreDeps: Ref[A]*)(
      factory: A => IO[List[(String, Item[String])]]
  ): Builder[Ref[Unit]] =
    val allDeps = dep +: moreDeps
    for
      id <- nextId("createPages")
      _  <- addNode(
              id,
              RuleAction.CreatePages(inputs =>
                val combined = allDeps.map(d => inputs(d).asInstanceOf[A]).reduceLeft(Semigroup[A].combine)
                factory(combined)
              )
            )
      _  <- allDeps.toList.traverse_(d => addEdge(d, id))
    yield id

  /** Build the DataGraph from a Builder */
  def buildGraph(builder: Builder[Unit]): DataGraph[String, RuleAction, Unit] =
    val initial = BuilderState(DataGraph.empty, 0)
    builder.runS(initial).value.graph

  /** Render a DataGraph as a Mermaid flowchart */
  def renderMermaid(graph: DataGraph[String, RuleAction, Unit]): String =
    Mermaid.flowchart(graph)(
      extractNodeId = identity,
      extractNodeName = action => Some(actionLabel(action)),
      extractNodeType = action => Some(actionShape(action))
    )(
      direction = MermaidDirection.LeftRight,
      defaultNode = MermaidShape.Square
    )

  private[dagbog] def actionLabel(action: RuleAction): String = action match
    case RuleAction.Match(glob, _, _, _, _, _) => s"match $glob"
    case RuleAction.MatchWith(glob, _, _, _)   => s"matchWith $glob"
    case RuleAction.Create(path, _)            => s"create $path"
    case RuleAction.LoadAll(glob)              => s"loadAll $glob"
    case RuleAction.BuildTags(glob, _)         => s"buildTags $glob"
    case RuleAction.CreateTagPages(_, _)       => "createTagPages"
    case _: RuleAction.CreatePages             => "createPages"

  private def actionShape(action: RuleAction): MermaidShape = action match
    case _: RuleAction.Match          => MermaidShape.Hexagon
    case _: RuleAction.MatchWith      => MermaidShape.Hexagon
    case _: RuleAction.Create         => MermaidShape.Hexagon
    case _: RuleAction.LoadAll        => MermaidShape.Round
    case _: RuleAction.BuildTags      => MermaidShape.Round
    case _: RuleAction.CreateTagPages => MermaidShape.Hexagon
    case _: RuleAction.CreatePages    => MermaidShape.Hexagon
