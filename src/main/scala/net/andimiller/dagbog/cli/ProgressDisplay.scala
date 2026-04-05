package net.andimiller.dagbog.cli

import cats.effect.IO
import cats.effect.std.Semaphore
import cats.effect.Ref
import cats.syntax.all.*
import net.andimiller.dagbog.RuleAction
import net.andimiller.hedgehogs.DataGraph
import net.andimiller.hedgehogs.dag.visitor.SimpleDagVisitor

enum NodeStatus:
  case Waiting, Running, Finished, Failed

class ProgressDisplay(
    graph: DataGraph[String, RuleAction, Unit],
    statusRef: Ref[IO, Map[String, NodeStatus]],
    renderLock: Semaphore[IO]
):
  private val layers: Vector[Vector[String]] = topoLayers(graph)

  def render: IO[Unit] =
    renderLock.permit.use { _ =>
      for
        status <- statusRef.get
        line    = buildLine(status)
        _      <- IO.blocking { System.out.print(s"\r  $line"); System.out.flush() }
      yield ()
    }

  private def buildLine(status: Map[String, NodeStatus]): String =
    layers
      .map { layer =>
        layer.map { nodeId =>
          status.getOrElse(nodeId, NodeStatus.Waiting) match
            case NodeStatus.Waiting  => "○"
            case NodeStatus.Running  => fansi.Color.Full(208)("●").render
            case NodeStatus.Finished => fansi.Color.Green("●").render
            case NodeStatus.Failed   => fansi.Color.Red("●").render
        }.mkString
      }
      .mkString(" ")

class ProgressVisitor(
    inner: SimpleDagVisitor[IO, String, RuleAction, Any, Unit],
    statusRef: Ref[IO, Map[String, NodeStatus]],
    display: ProgressDisplay
) extends SimpleDagVisitor[IO, String, RuleAction, Any, Unit]:

  private def updateStatus(id: String, status: NodeStatus): IO[Unit] =
    statusRef.update(_.updated(id, status))

  def run(id: String, node: RuleAction, inputs: Map[String, Any]): IO[Any] =
    updateStatus(id, NodeStatus.Running) >> display.render >>
      inner
        .run(id, node, inputs)
        .flatTap(_ => updateStatus(id, NodeStatus.Finished) >> display.render)
        .onError(_ => updateStatus(id, NodeStatus.Failed) >> display.render)

private def topoLayers(graph: DataGraph[String, RuleAction, Unit]): Vector[Vector[String]] =
  val allNodes = graph.nodes
  var inDegree = allNodes.map(n => n -> graph.inbound(n).size).toMap
  var assigned = Set.empty[String]
  val layers   = Vector.newBuilder[Vector[String]]

  while assigned.size < allNodes.size do
    val layer = allNodes.filter(n => !assigned(n) && inDegree(n) == 0).toVector.sorted
    if layer.isEmpty then
      // safety: break cycle by taking remaining unassigned nodes
      layers += (allNodes -- assigned).toVector.sorted
      assigned = allNodes
    else
      layers += layer
      assigned = assigned ++ layer
      // decrement in-degree for successors
      layer.foreach { n =>
        graph.outgoing(n).foreach { succ =>
          inDegree = inDegree.updated(succ, inDegree(succ) - 1)
        }
      }

  layers.result()
