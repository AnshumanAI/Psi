package psi.graph

import psi.PsiError
import psi.runtime.SessionState

/** Default coding turn: expand -> compact -> act, then drain steer / follow-up.
  *
  * `act` is the llm4s agent loop (or a test double). This graph sequences
  * specialist arrows; it does not replace tool execution.
  */
object TurnGraph:
  final case class TurnState(
    session: SessionState,
    input: String,
    cancelled: () => Boolean = () => false
  )

  def expand: Graph.Node[TurnState] =
    Graph.node { t =>
      if t.cancelled() then Left(PsiError.Cancelled())
      else if t.input.trim.isEmpty then Left(PsiError.Protocol("empty prompt"))
      else Right(t.copy(input = t.input.trim))
    }

  def drainSteer: Graph.Node[TurnState] =
    Graph.node { t =>
      if t.cancelled() then Left(PsiError.Cancelled())
      else
        val (msg, next) = t.session.takeSteer
        msg match
          case None        => Left(PsiError.Protocol("steer queue empty"))
          case Some(input) => Right(t.copy(session = next, input = input))
    }

  def drainFollowUp: Graph.Node[TurnState] =
    Graph.node { t =>
      if t.cancelled() then Left(PsiError.Cancelled())
      else
        val (msg, next) = t.session.takeFollowUp
        msg match
          case None        => Left(PsiError.Protocol("follow-up queue empty"))
          case Some(input) => Right(t.copy(session = next, input = input))
    }

  def route(id: String, t: TurnState): Graph.Route =
    if t.cancelled() then Graph.Route.End
    else
      id match
        case "expand" | "steer" | "followUp" => Graph.Route.Next("beforeCompact")
        case "beforeCompact"                 => Graph.Route.Next("compact")
        case "compact"                       => Graph.Route.Next("beforePrompt")
        case "beforePrompt"                  => Graph.Route.Next("act")
        case "act" =>
          if t.session.steering.nonEmpty then Graph.Route.Next("steer")
          else if t.session.followUp.nonEmpty then Graph.Route.Next("followUp")
          else Graph.Route.End
        case _ => Graph.Route.End

  def compile(
    compact: Graph.Node[TurnState],
    act: Graph.Node[TurnState],
    expandNode: Graph.Node[TurnState] = expand,
    hooks: ExtensionHooks = ExtensionHooks.empty
  ): Graph.Compiled[TurnState] =
    Graph.compile(
      "expand",
      "expand"        -> expandNode,
      "beforeCompact" -> hooks.compactNode,
      "compact"       -> compact,
      "beforePrompt"  -> hooks.promptNode,
      "act"           -> act,
      "steer"         -> drainSteer,
      "followUp"      -> drainFollowUp
    )(route, maxHops = 64)

  def noopCompact: Graph.Node[TurnState] = Graph.pure(identity)

  /** Optional arrows around compact and the llm4s act node. */
  final case class ExtensionHooks(
    beforeCompact: Vector[Graph.Node[TurnState]] = Vector.empty,
    beforePrompt: Vector[Graph.Node[TurnState]] = Vector.empty
  ):
    def andThen(other: ExtensionHooks): ExtensionHooks =
      ExtensionHooks(
        beforeCompact ++ other.beforeCompact,
        beforePrompt ++ other.beforePrompt
      )

    def compactNode: Graph.Node[TurnState] = Graph.compose(beforeCompact*)
    def promptNode: Graph.Node[TurnState]  = Graph.compose(beforePrompt*)

  object ExtensionHooks:
    val empty: ExtensionHooks = ExtensionHooks()
