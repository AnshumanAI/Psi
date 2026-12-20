package psi.tui

import org.llm4s.agent.streaming.AgentEvent
import org.llm4s.llmconnect.model.{AssistantMessage, Message, UserMessage}
import psi.runtime.AgentSession
import psi.session.{LoadedSession, MessageEntry}
import termflow.tui.*

import scala.collection.mutable.Queue

enum Role:
  case System, User, Assistant, Tool, Status
  def label: String = this match
    case System    => "system"
    case User      => "you"
    case Assistant => "psi"
    case Tool      => "tool"
    case Status    => "status"

final case class Entry(role: Role, content: String)

object Entry:
  def saved(loaded: LoadedSession): Vector[Entry] =
    transcript(loaded.activePath.collect { case MessageEntry(_, _, _, message) => message })

  private def transcript(messages: Vector[Message]): Vector[Entry] =
    messages.collect {
      case UserMessage(content)                          => Entry(Role.User, content)
      case msg: AssistantMessage if msg.content.nonEmpty => Entry(Role.Assistant, msg.content)
    }

enum Pending:
  case Idle
  case Running(generation: Long)

final class EventPump:
  private val queue    = Queue.empty[AgentEvent]
  private var notified = false
  private var closed   = false

  /** True when the caller must schedule a UI notification. */
  def offer(ev: AgentEvent): Boolean = synchronized {
    if closed then false
    else
      queue.enqueue(ev)
      val notify = !notified
      notified = true
      notify
  }

  /** Drain a render-sized batch, returning whether another notification is needed. */
  def drain(max: Int = 64): (Vector[AgentEvent], Boolean) = synchronized {
    val batch = Vector.fill(math.min(max, queue.size))(queue.dequeue())
    notified = queue.nonEmpty
    (batch, notified)
  }

  def closeAndDrain(): Vector[AgentEvent] = synchronized {
    closed = true
    notified = false
    val remaining = queue.toVector
    queue.clear()
    remaining
  }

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
    case PumpTick(generation: Long)
    case RunComplete(generation: Long)
    case RunFailed(generation: Long, message: String)
    case ScrollBy(delta: Int)
    case ScrollToEnd
    case Quit
    case NoOp
