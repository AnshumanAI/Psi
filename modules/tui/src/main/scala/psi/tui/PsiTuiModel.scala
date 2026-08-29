package psi.tui

import org.llm4s.agent.streaming.AgentEvent
import psi.runtime.AgentSession
import termflow.tui.*

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicBoolean

enum Role:
  case System, User, Assistant, Tool, Status
  def label: String = this match
    case System    => "system"
    case User      => "you"
    case Assistant => "psi"
    case Tool      => "tool"
    case Status    => "status"

final case class Entry(role: Role, content: String)

enum Pending:
  case Idle
  case Running(generation: Long)

final class EventPump:
  private val queue   = new ConcurrentLinkedQueue[AgentEvent]()
  private val stopped = new AtomicBoolean(false)

  def offer(ev: AgentEvent): Unit =
    if !stopped.get() then queue.offer(ev): Unit

  def drain(max: Int = 64): Vector[AgentEvent] =
    val buf = Vector.newBuilder[AgentEvent]
    var i   = 0
    var c   = queue.poll()
    while c != null && i < max do
      buf += c
      i += 1
      c = if i < max then queue.poll() else null
    buf.result()

  def stop(): Unit = stopped.set(true)

object PsiTuiModel:
  final case class Model(
    width: Int,
    height: Int,
    session: AgentSession,
    entries: Vector[Entry],
    scrollOffset: Int,
    autoTail: Boolean,
    prompt: PromptHistory.State,
    pending: Pending,
    status: String,
    generation: Long,
    pump: EventPump
  )

  enum Msg:
    case Resize(width: Int, height: Int)
    case ConsoleInputKey(key: KeyDecoder.InputKey)
    case ConsoleInputError(error: Throwable)
    case Submit(text: String)
    case AppendHelp
    case PumpTick
    case RunComplete(generation: Long)
    case RunFailed(generation: Long, message: String)
    case ScrollBy(delta: Int)
    case ScrollToEnd
    case Quit
    case NoOp
