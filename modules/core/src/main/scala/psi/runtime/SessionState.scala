package psi.runtime

import org.llm4s.agent.AgentState
import org.llm4s.llmconnect.model.Conversation
import psi.session.LoadedSession

import java.nio.file.Path

enum QueueMode:
  case OneAtATime, All

object QueueMode:
  def fromString(raw: String): QueueMode =
    raw.trim.toLowerCase match
      case "all" => All
      case _     => OneAtATime

final case class SessionState(
  persist: Boolean,
  cwd: Path,
  loaded: Option[LoadedSession],
  agent: Option[AgentState],
  steering: Vector[String] = Vector.empty,
  followUp: Vector[String] = Vector.empty,
  steeringMode: QueueMode = QueueMode.OneAtATime,
  followUpMode: QueueMode = QueueMode.OneAtATime,
  thinking: ThinkingLevel = ThinkingLevel.Off
):
  def leafId: Option[String] = loaded.flatMap(_.leafId)

  def conversation: Conversation =
    loaded.map(_.conversation).getOrElse(Conversation(Seq.empty))

  def enqueueSteer(text: String): SessionState =
    copy(steering = steering :+ text)

  def enqueueFollowUp(text: String): SessionState =
    copy(followUp = followUp :+ text)

  def clearQueue: SessionState =
    copy(steering = Vector.empty, followUp = Vector.empty)

  def takeSteer: (Option[String], SessionState) =
    take(steering, steeringMode) match
      case (None, _)        => (None, this)
      case (Some(msg), rest) => (Some(msg), copy(steering = rest))

  def takeFollowUp: (Option[String], SessionState) =
    take(followUp, followUpMode) match
      case (None, _)         => (None, this)
      case (Some(msg), rest) => (Some(msg), copy(followUp = rest))

  private def take(queue: Vector[String], mode: QueueMode): (Option[String], Vector[String]) =
    if queue.isEmpty then (None, queue)
    else
      mode match
        case QueueMode.OneAtATime => (Some(queue.head), queue.tail)
        case QueueMode.All        => (Some(queue.mkString("\n")), Vector.empty)
