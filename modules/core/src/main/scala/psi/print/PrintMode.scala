package psi.print

import org.llm4s.agent.streaming.AgentEvent
import psi.PsiError
import psi.runtime.AgentSession

object PrintMode:
  def run(session: AgentSession, prompt: String, json: Boolean): PsiError.Result[Unit] =
    val out = System.out
    session
      .prompt(
        prompt,
        {
          case AgentEvent.TextDelta(delta, _) if !json =>
            out.print(delta)
            out.flush()
          case AgentEvent.ToolCallStarted(_, name, args, _) if !json =>
            out.println(s"\n[tool $name $args]")
          case AgentEvent.ToolCallCompleted(_, name, result, success, _, _) if !json =>
            val status = if success then "ok" else "error"
            out.println(s"[tool $name $status] ${result.take(400)}")
          case AgentEvent.AgentFailed(error, _, _) if !json =>
            out.println(s"\nerror: ${error.formatted}")
          case ev if json =>
            out.println(eventJson(ev))
          case _ => ()
        }
      )
      .map { state =>
        if !json then
          if !state.conversation.messages.exists(_.content.nonEmpty) then ()
          out.println()
        ()
      }

  private def eventJson(ev: AgentEvent): String =
    val tpe = ev.getClass.getSimpleName
    ujson.write(ujson.Obj("type" -> tpe, "event" -> ev.toString.take(2000)))
