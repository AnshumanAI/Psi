package psi.graph

import org.llm4s.agent.streaming.AgentEvent
import psi.PsiError
import psi.runtime.AgentSession

/** One coding turn as a tiny graph: plan -> act -> (review | end).
  *
  * `act` is the existing llm4s agent loop (tools included). The graph only
  * sequences specialist prompts; it is not a second tool runtime.
  */
object CodingGraph:
  final case class State(
    task: String,
    plan: Option[String] = None,
    answer: Option[String] = None,
    hops: Int = 0
  )

  def run(
    session: AgentSession,
    task: String,
    onEvent: AgentEvent => Unit = _ => ()
  ): PsiError.Result[State] =
    val plan = Graph.node[State] { s =>
      session
        .prompt(s"Make a short implementation plan (no tools yet) for:\n${s.task}", onEvent)
        .map(state => s.copy(plan = Some(state.conversation.messages.lastOption.map(_.content).getOrElse("")), hops = s.hops + 1))
    }
    val act = Graph.node[State] { s =>
      val extra = s.plan.map(p => s"Follow this plan:\n$p\n\n").getOrElse("")
      session
        .prompt(s"${extra}Execute the task with tools as needed:\n${s.task}", onEvent)
        .map(_ => s.copy(answer = session.lastAssistantText, hops = s.hops + 1))
    }
    val graph = Graph.compile[State](
      "plan",
      "plan" -> plan,
      "act"  -> act
    ) { (id, s) =>
      id match
        case "plan" => Graph.Route.Next("act")
        case _      => Graph.Route.End
    }
    graph.run(State(task))
