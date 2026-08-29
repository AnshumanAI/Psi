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
  name: Option[String]
)

object SessionHeader:
  val CurrentVersion: Int = 3

  def create(cwd: String, name: Option[String]): SessionHeader =
    SessionHeader(
      version = CurrentVersion,
      id = UUID.randomUUID().toString,
      timestamp = Instant.now().toString,
      cwd = cwd,
      name = name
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
  tokensBefore: Int
) extends SessionEntry:
  def tpe: String = "compaction"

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
    ujson.write(obj)

  def writeEntry(entry: SessionEntry): String =
    entry match
      case MessageEntry(id, parentId, timestamp, message) =>
        val obj = ujson.Obj(
          "type"      -> "message",
          "id"        -> id,
          "parentId"  -> parentId.map(ujson.Str(_)).getOrElse(ujson.Null),
          "timestamp" -> timestamp,
          "message"   -> ujson.read(write(message))
        )
        ujson.write(obj)
      case CompactionEntry(id, parentId, timestamp, summary, tokensBefore) =>
        ujson.write(
          ujson.Obj(
            "type"         -> "compaction",
            "id"           -> id,
            "parentId"     -> parentId.map(ujson.Str(_)).getOrElse(ujson.Null),
            "timestamp"    -> timestamp,
            "summary"      -> summary,
            "tokensBefore" -> tokensBefore
          )
        )

  def readHeader(line: String): Either[String, SessionHeader] =
    try
      val obj = ujson.read(line).obj
      if obj.get("type").flatMap(_.strOpt).contains("session") then
        Right(
          SessionHeader(
            version = obj("version").num.toInt,
            id = obj("id").str,
            timestamp = obj("timestamp").str,
            cwd = obj("cwd").str,
            name = obj.get("name").flatMap(_.strOpt)
          )
        )
      else Left("first line is not a session header")
    catch case ex: Exception => Left(ex.getMessage)

  def readEntry(line: String): Either[String, SessionEntry] =
    try
      val obj = ujson.read(line).obj
      val id  = obj("id").str
      val parentId = obj.get("parentId") match
        case Some(ujson.Str(s)) => Some(s)
        case _                  => None
      val timestamp = obj("timestamp").str
      obj("type").str match
        case "message" =>
          Right(MessageEntry(id, parentId, timestamp, read[Message](obj("message"))))
        case "compaction" =>
          Right(
            CompactionEntry(
              id,
              parentId,
              timestamp,
              obj("summary").str,
              obj("tokensBefore").num.toInt
            )
          )
        case other => Left(s"unsupported entry type: $other")
    catch case ex: Exception => Left(ex.getMessage)
