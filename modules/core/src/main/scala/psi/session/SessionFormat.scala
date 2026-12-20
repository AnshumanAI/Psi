package psi.session

import org.llm4s.llmconnect.model.Message
import upickle.default.*

import java.time.Instant
import java.util.UUID
import scala.util.Random

final case class SessionHeader(
    version: Int,
    id: String,
    timestamp: String,
    cwd: String,
    name: Option[String],
    parentSession: Option[String] = None
)

object SessionHeader:
  val CurrentVersion: Int = 3

  def create(cwd: String, name: Option[String], parentSession: Option[String] = None): SessionHeader =
    SessionHeader(
      version = CurrentVersion,
      id = UUID.randomUUID().toString,
      timestamp = Instant.now().toString,
      cwd = cwd,
      name = name,
      parentSession = parentSession
    )

sealed trait SessionEntry:
  def id: String
  def parentId: Option[String]
  def timestamp: String
  def tpe: String

final case class MessageEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    message: Message
) extends SessionEntry:
  def tpe: String = "message"

final case class CompactionEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    summary: String,
    tokensBefore: Int,
    firstKeptEntryId: Option[String] = None
) extends SessionEntry:
  def tpe: String = "compaction"

final case class BranchSummaryEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    summary: String,
    fromId: Option[String]
) extends SessionEntry:
  def tpe: String = "branch_summary"

final case class ModelChangeEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    provider: String,
    modelId: String
) extends SessionEntry:
  def tpe: String = "model_change"

final case class ThinkingLevelChangeEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    thinkingLevel: String
) extends SessionEntry:
  def tpe: String = "thinking_level_change"

final case class LabelEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    targetId: String,
    label: String
) extends SessionEntry:
  def tpe: String = "label"

final case class SessionNameEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    sessionId: String,
    name: String
) extends SessionEntry:
  def tpe: String = "session_name"

final case class UnknownEntry(
    id: String,
    parentId: Option[String],
    timestamp: String,
    tpe: String,
    raw: ujson.Value
) extends SessionEntry

object SessionIds:
  def next(): String =
    f"${Random.nextInt(0x10000000)}%08x"

object SessionCodec:
  def writeHeader(header: SessionHeader): String =
    val obj = ujson.Obj(
      "type"      -> "session",
      "version"   -> header.version,
      "id"        -> header.id,
      "timestamp" -> header.timestamp,
      "cwd"       -> header.cwd
    )
    header.name.foreach(n => obj("name") = n)
    header.parentSession.foreach(p => obj("parentSession") = p)
    ujson.write(obj)

  def writeEntry(entry: SessionEntry): String =
    lazy val obj = ujson.Obj(
      "type"      -> entry.tpe,
      "id"        -> entry.id,
      "parentId"  -> entry.parentId.map(ujson.Str(_)).getOrElse(ujson.Null),
      "timestamp" -> entry.timestamp
    )
    entry match
      case unknown: UnknownEntry => return ujson.write(unknown.raw)
      case MessageEntry(_, _, _, message) =>
        obj("message") = ujson.read(write(message))
      case CompactionEntry(_, _, _, summary, tokensBefore, firstKept) =>
        obj("summary") = summary
        obj("tokensBefore") = tokensBefore
        firstKept.foreach(id => obj("firstKeptEntryId") = id)
      case BranchSummaryEntry(_, _, _, summary, fromId) =>
        obj("summary") = summary
        obj("fromId") = fromId.map(ujson.Str(_)).getOrElse(ujson.Null)
      case ModelChangeEntry(_, _, _, provider, modelId) =>
        obj("provider") = provider
        obj("modelId") = modelId
      case ThinkingLevelChangeEntry(_, _, _, thinkingLevel) =>
        obj("thinkingLevel") = thinkingLevel
      case LabelEntry(_, _, _, targetId, label) =>
        obj("targetId") = targetId
        obj("label") = label
      case SessionNameEntry(_, _, _, sessionId, name) =>
        obj("sessionId") = sessionId
        obj("name") = name
    ujson.write(obj)

  def readHeader(line: String): Either[String, SessionHeader] =
    try
      val obj = ujson.read(line).obj
      if obj.get("type").flatMap(_.strOpt).contains("session") then
        val version = obj("version").num.toInt
        if version <= 0 then Left(s"unsupported session version: $version")
        else
          Right(
            SessionHeader(
              version = version,
              id = obj("id").str,
              timestamp = obj("timestamp").str,
              cwd = obj("cwd").str,
              name = obj.get("name").flatMap(_.strOpt),
              parentSession = obj.get("parentSession").flatMap(_.strOpt)
            )
          )
      else Left("first line is not a session header")
    catch case ex: Exception => Left(ex.getMessage)

  def readEntry(line: String): Either[String, SessionEntry] =
    readEntry(line, SessionHeader.CurrentVersion)

  def readEntry(line: String, version: Int): Either[String, SessionEntry] =
    try
      val raw       = ujson.read(line)
      val obj       = raw.obj
      val id        = obj("id").str
      val parentId  = strOpt(obj, "parentId")
      val timestamp = obj("timestamp").str
      val tpe       = obj("type").str
      if version <= 0 then Left(s"unsupported session version: $version")
      else if !KnownEntryTypes.contains(tpe) then Right(UnknownEntry(id, parentId, timestamp, tpe, raw))
      else
        version match
          case 1 => readEntryV1(tpe, obj, id, parentId, timestamp)
          case 2 => readEntryV2(tpe, obj, id, parentId, timestamp)
          case _ => readEntryV3(tpe, obj, id, parentId, timestamp)
    catch case ex: Exception => Left(ex.getMessage)

  private val KnownEntryTypes = Set(
    "message",
    "compaction",
    "branch_summary",
    "model_change",
    "thinking_level_change",
    "label",
    "session_name"
  )

  // Versions 1 and 2 have the same known entry shapes as version 3. Keep
  // separate dispatch points so a future format change can branch by version.
  private def readEntryV1(
      tpe: String,
      obj: collection.Map[String, ujson.Value],
      id: String,
      parentId: Option[String],
      timestamp: String
  ): Either[String, SessionEntry] = readKnownEntry(tpe, obj, id, parentId, timestamp)

  private def readEntryV2(
      tpe: String,
      obj: collection.Map[String, ujson.Value],
      id: String,
      parentId: Option[String],
      timestamp: String
  ): Either[String, SessionEntry] = readKnownEntry(tpe, obj, id, parentId, timestamp)

  private def readEntryV3(
      tpe: String,
      obj: collection.Map[String, ujson.Value],
      id: String,
      parentId: Option[String],
      timestamp: String
  ): Either[String, SessionEntry] = readKnownEntry(tpe, obj, id, parentId, timestamp)

  private def readKnownEntry(
      tpe: String,
      obj: collection.Map[String, ujson.Value],
      id: String,
      parentId: Option[String],
      timestamp: String
  ): Either[String, SessionEntry] =
    tpe match
      case "message" =>
        Right(MessageEntry(id, parentId, timestamp, read[Message](obj("message"))))
      case "compaction" =>
        Right(
          CompactionEntry(
            id,
            parentId,
            timestamp,
            obj("summary").str,
            obj("tokensBefore").num.toInt,
            strOpt(obj, "firstKeptEntryId")
          )
        )
      case "branch_summary" =>
        Right(BranchSummaryEntry(id, parentId, timestamp, obj("summary").str, strOpt(obj, "fromId")))
      case "model_change" =>
        Right(ModelChangeEntry(id, parentId, timestamp, obj("provider").str, obj("modelId").str))
      case "thinking_level_change" =>
        Right(ThinkingLevelChangeEntry(id, parentId, timestamp, obj("thinkingLevel").str))
      case "label" =>
        Right(LabelEntry(id, parentId, timestamp, obj("targetId").str, obj("label").str))
      case "session_name" =>
        Right(SessionNameEntry(id, parentId, timestamp, obj("sessionId").str, obj("name").str))
      case _ => Left("unknown entry type")

  private def strOpt(obj: collection.Map[String, ujson.Value], key: String): Option[String] =
    obj.get(key).flatMap(_.strOpt)
