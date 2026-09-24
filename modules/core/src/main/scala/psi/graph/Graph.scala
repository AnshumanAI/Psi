package psi.graph

import cats.data.Kleisli
import psi.PsiError

/** LangGraph-style state machine: named Kleisli arrows plus a router.
  *
  * Each node is `S => Result[S]`. Edges are not data; `route(nodeId, state)`
  * decides the next node or `End`. Cycles are allowed up to `maxHops`.
  *
  * This sits *above* llm4s `Agent`, which remains the tool-calling loop
  * inside a node. Do not replace `AgentSession.prompt` with a graph unless
  * the node is a specialist (plan / review / retrieve).
  */
object Graph:
  type Result[A] = PsiError.Result[A]
  type Node[S]   = Kleisli[Result, S, S]

  def node[S](run: S => Result[S]): Node[S] = Kleisli(run)

  def pure[S](f: S => S): Node[S] = Kleisli(s => Right(f(s)))

  def compose[S](nodes: Node[S]*): Node[S] =
    nodes.foldLeft(pure[S](identity)) { (acc, n) =>
      Kleisli(s => acc.run(s).flatMap(n.run))
    }

  enum Route:
    case Next(id: String)
    case End

  final case class Compiled[S](
    nodes: Map[String, Node[S]],
    start: String,
    route: (String, S) => Route,
    maxHops: Int = 32
  ):
    def run(initial: S): Result[S] =
      def loop(id: String, state: S, hops: Int): Result[S] =
        if hops > maxHops then Left(PsiError.Protocol(s"graph exceeded $maxHops hops at node '$id'"))
        else
          nodes.get(id) match
            case None => Left(PsiError.Protocol(s"unknown graph node: $id"))
            case Some(step) =>
              step.run(state).flatMap { next =>
                route(id, next) match
                  case Route.End       => Right(next)
                  case Route.Next(nid) => loop(nid, next, hops + 1)
              }

      loop(start, initial, 0)

  def compile[S](
    start: String,
    nodes: (String, Node[S])*
  )(route: (String, S) => Route, maxHops: Int = 32): Compiled[S] =
    Compiled(nodes.toMap, start, route, maxHops)
