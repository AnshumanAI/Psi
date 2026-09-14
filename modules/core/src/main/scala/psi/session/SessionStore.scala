package psi.session

import org.llm4s.llmconnect.model.{ Conversation, Message, SystemMessage }
import psi.PsiError

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path, StandardOpenOption }
import java.time.{ Instant, LocalDateTime, ZoneOffset }
import java.time.format.DateTimeFormatter
import scala.jdk.CollectionConverters.*
import scala.util.Try

final case class LoadedSession(
  path: Path,
  header: SessionHeader,
  entries: Vector[SessionEntry],
  leafId: Option[String]
):
  def conversation: Conversation =
    SessionTree.conversation(entries, leafId)

  def activePath: Vector[SessionEntry] = SessionTree.pathTo(entries, leafId)

  def lastParentId: Option[String] = leafId.orElse(entries.lastOption.map(_.id))

object SessionStore:
  private val stampFmt = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss")

  def homeDir: Path =
    Path.of(sys.props.getOrElse("user.home", ".")).resolve(".psi").resolve("agent")

  def sessionsRoot: Path = homeDir.resolve("sessions")

  def slug(cwd: Path): String =
    cwd.toAbsolutePath.normalize().toString.replace('\\', '-').replace('/', '-').replace(':', '-')

  def dirFor(cwd: Path): Path =
    sessionsRoot.resolve(slug(cwd))

  def create(cwd: Path, name: Option[String]): PsiError.Result[LoadedSession] =
    Try {
      val dir    = dirFor(cwd)
      Files.createDirectories(dir)
      val stamp  = LocalDateTime.now(ZoneOffset.UTC).format(stampFmt)
      val path   = dir.resolve(s"${stamp}_${java.util.UUID.randomUUID().toString.take(8)}.jsonl")
      val header = SessionHeader.create(cwd.toAbsolutePath.normalize().toString, name)
      Files.writeString(path, SessionCodec.writeHeader(header) + System.lineSeparator(), StandardCharsets.UTF_8)
      LoadedSession(path, header, Vector.empty, None)
    }.toEither.left.map(ex => PsiError.fromThrowable("failed to create session", ex))

  def append(session: LoadedSession, entry: SessionEntry): PsiError.Result[LoadedSession] =
    Try {
      Files.writeString(
        session.path,
        SessionCodec.writeEntry(entry) + System.lineSeparator(),
        StandardCharsets.UTF_8,
        StandardOpenOption.APPEND
      )
      session.copy(entries = session.entries :+ entry, leafId = Some(entry.id))
    }.toEither.left.map(ex => PsiError.fromThrowable("failed to append session entry", ex))

  def appendMessage(session: LoadedSession, message: Message): PsiError.Result[LoadedSession] =
    val entry = MessageEntry(
      id = SessionIds.next(),
      parentId = session.lastParentId,
      timestamp = Instant.now().toString,
      message = message
    )
    append(session, entry)

  def load(path: Path): PsiError.Result[LoadedSession] =
    Try(Files.readAllLines(path, StandardCharsets.UTF_8).asScala.toVector).toEither.left
      .map(ex => PsiError.fromThrowable(s"failed to read $path", ex))
      .flatMap { lines =>
        val nonEmpty = lines.map(_.trim).filter(_.nonEmpty)
        if nonEmpty.isEmpty then Left(PsiError.Session(s"empty session file: $path"))
        else
          for
            header <- SessionCodec.readHeader(nonEmpty.head).left.map(PsiError.Session.apply)
            entries <- nonEmpty.tail.foldLeft[PsiError.Result[Vector[SessionEntry]]](Right(Vector.empty)) {
              case (acc, line) =>
                acc.flatMap { xs =>
                  SessionCodec.readEntry(line).left.map(PsiError.Session.apply).map(xs :+ _)
                }
            }
          yield LoadedSession(path, header, entries, entries.lastOption.map(_.id))
      }

  def list(cwd: Path): PsiError.Result[Vector[LoadedSession]] =
    val dir = dirFor(cwd)
    if !Files.isDirectory(dir) then Right(Vector.empty)
    else
      Try {
        Files
          .list(dir)
          .iterator()
          .asScala
          .filter(_.getFileName.toString.endsWith(".jsonl"))
          .toVector
          .sortBy(p => Files.getLastModifiedTime(p).toMillis)(using Ordering.Long.reverse)
      }.toEither.left
        .map(ex => PsiError.fromThrowable("failed to list sessions", ex))
        .flatMap { paths =>
          paths.foldLeft[PsiError.Result[Vector[LoadedSession]]](Right(Vector.empty)) { (acc, path) =>
            acc.flatMap(xs => load(path).map(xs :+ _))
          }
        }

  def mostRecent(cwd: Path): PsiError.Result[Option[LoadedSession]] =
    list(cwd).map(_.headOption)

  def find(cwd: Path, pathOrId: String): PsiError.Result[Option[LoadedSession]] =
    val asPath = Path.of(pathOrId)
    if Files.isRegularFile(asPath) then load(asPath).map(Some(_))
    else
      list(cwd).map { sessions =>
        sessions.find { s =>
          s.header.id == pathOrId || s.header.id.startsWith(pathOrId) ||
          s.path.getFileName.toString.contains(pathOrId)
        }
      }

  def setLeaf(session: LoadedSession, id: String): PsiError.Result[LoadedSession] =
    if SessionTree.exists(session.entries, id) then Right(session.copy(leafId = Some(id)))
    else Left(PsiError.Session(s"unknown entry id $id"))

  def fork(
    from: LoadedSession,
    cwd: Path,
    atLeaf: Option[String],
    name: Option[String]
  ): PsiError.Result[LoadedSession] =
    val leaf    = atLeaf.orElse(from.leafId)
    val copied  = SessionTree.pathTo(from.entries, leaf)
    val created = create(cwd, name).map { blank =>
      blank.copy(header = blank.header.copy(parentSession = Some(from.path.toString)))
    }
    created.flatMap { blank =>
      Try {
        Files.writeString(
          blank.path,
          SessionCodec.writeHeader(blank.header.copy(parentSession = Some(from.path.toString))) +
            System.lineSeparator(),
          StandardCharsets.UTF_8
        )
      }.toEither.left
        .map(ex => PsiError.fromThrowable("failed to rewrite forked header", ex))
        .flatMap { _ =>
          copied.foldLeft[PsiError.Result[LoadedSession]](
            Right(blank.copy(header = blank.header.copy(parentSession = Some(from.path.toString))))
          ) { (acc, entry) =>
            acc.flatMap(append(_, entry))
          }
        }
    }

  def cloneBranch(from: LoadedSession, cwd: Path, name: Option[String]): PsiError.Result[LoadedSession] =
    fork(from, cwd, from.leafId, name)

  def conversationWithoutSystem(conversation: Conversation): Conversation =
    Conversation(conversation.messages.filterNot(_.isInstanceOf[SystemMessage]))
