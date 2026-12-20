package psi.session

import org.llm4s.llmconnect.model.{Conversation, Message, SystemMessage}
import psi.PsiError

import java.nio.charset.StandardCharsets
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.time.{Instant, LocalDateTime, ZoneOffset}
import java.time.format.DateTimeFormatter
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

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
      val path   = newSessionPath(cwd)
      val header = SessionHeader.create(cwd.toAbsolutePath.normalize().toString, name)
      writeSynced(path, SessionCodec.writeHeader(header) + System.lineSeparator(), createNew = true)
      LoadedSession(path, header, Vector.empty, None)
    }.toEither.left.map(ex => PsiError.fromThrowable("failed to create session", ex))

  def append(session: LoadedSession, entry: SessionEntry): PsiError.Result[LoadedSession] =
    Try {
      appendSynced(session.path, SessionCodec.writeEntry(entry) + System.lineSeparator())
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

  def rename(session: LoadedSession, name: String): PsiError.Result[LoadedSession] =
    val label = name.trim
    if label.isEmpty then Left(PsiError.Session("name must not be empty"))
    else
      val entry = SessionNameEntry(
        SessionIds.next(),
        session.lastParentId,
        Instant.now().toString,
        session.header.id,
        label
      )
      append(session, entry).map(s => s.copy(header = s.header.copy(name = Some(label))))

  def load(path: Path): PsiError.Result[LoadedSession] =
    Try(Files.readAllLines(path, StandardCharsets.UTF_8).asScala.toVector).toEither.left
      .map(ex => PsiError.fromThrowable(s"failed to read $path", ex))
      .flatMap { lines =>
        val nonEmpty = lines.zipWithIndex.filterNot(_._1.isBlank)
        if nonEmpty.isEmpty then Left(PsiError.Session(s"empty session file: $path"))
        else
          def parseError(index: Int)(detail: String): PsiError =
            PsiError.Session(s"$path:${index + 1}: $detail")

          val (first, firstIndex) = nonEmpty.head
          for
            header <- SessionCodec.readHeader(first).left.map(parseError(firstIndex))
            entries <- nonEmpty.tail.foldLeft[PsiError.Result[Vector[SessionEntry]]](Right(Vector.empty)) {
              case (acc, (line, index)) =>
                acc.flatMap { xs =>
                  SessionCodec.readEntry(line, header.version).left.map(parseError(index)).map(xs :+ _)
                }
            }
          yield
            // A fork can carry source name events, but only its own name updates apply.
            val name = entries.reverseIterator
              .collectFirst {
                case e: SessionNameEntry if e.sessionId == header.id => e.name
              }
              .orElse(header.name)
            LoadedSession(path, header.copy(name = name), entries, entries.lastOption.map(_.id))
      }

  def list(cwd: Path): PsiError.Result[Vector[LoadedSession]] =
    val dir = dirFor(cwd)
    if !Files.isDirectory(dir) then Right(Vector.empty)
    else
      Using(Files.list(dir)) { paths =>
        paths
          .iterator()
          .asScala
          .filter(p => p.getFileName.toString.endsWith(".jsonl") && Files.isRegularFile(p))
          .flatMap(p => Try(Files.getLastModifiedTime(p).toMillis).toOption.map(_ -> p))
          .toVector
          .sortBy(_._1)(using Ordering.Long.reverse)
      }.toEither.left
        .map(ex => PsiError.fromThrowable("failed to list sessions", ex))
        .map { paths =>
          val current = cwd.toAbsolutePath.normalize()
          paths.flatMap { case (_, path) => load(path).toOption }.filter { session =>
            // Two different directory names can produce the same legacy slug.
            Try(Path.of(session.header.cwd).toAbsolutePath.normalize() == current).getOrElse(false)
          }
        }

  def mostRecent(cwd: Path): PsiError.Result[Option[LoadedSession]] =
    list(cwd).map(_.find(s => s.header.name.nonEmpty || s.entries.exists(_.isInstanceOf[MessageEntry])))

  def find(cwd: Path, pathOrId: String): PsiError.Result[Option[LoadedSession]] =
    val ref = pathOrId.trim
    if ref.isEmpty then Left(PsiError.Session("session reference must not be empty"))
    else
      Try(cwd.resolve(Path.of(ref)).normalize()).toEither.left
        .map(ex => PsiError.fromThrowable("invalid session reference", ex))
        .flatMap { asPath =>
          if Files.isRegularFile(asPath) then load(asPath).map(Some(_))
          else
            list(cwd).flatMap { sessions =>
              val exact = sessions.find(s => s.header.id == ref || s.path.getFileName.toString == ref)
              val matches = exact.toVector match
                case Vector() => sessions.filter(_.header.id.startsWith(ref))
                case found    => found
              if matches.size > 1 then Left(PsiError.Session(s"ambiguous session id: $ref; use the full id"))
              else Right(matches.headOption)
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
    Try {
      val copied = SessionTree.pathTo(from.entries, atLeaf.orElse(from.leafId))
      val path   = newSessionPath(cwd)
      val header = SessionHeader.create(
        cwd.toAbsolutePath.normalize().toString,
        name,
        Some(from.path.toString)
      )
      val temp = Files.createTempFile(path.getParent, ".psi-fork-", ".tmp")
      try
        val contents =
          (SessionCodec.writeHeader(header) +: copied.map(SessionCodec.writeEntry)).mkString(System.lineSeparator()) +
            System.lineSeparator()
        writeSynced(temp, contents, createNew = false)
        Files.move(temp, path, StandardCopyOption.ATOMIC_MOVE)
        LoadedSession(path, header, copied, copied.lastOption.map(_.id))
      finally Files.deleteIfExists(temp)
    }.toEither.left.map(ex => PsiError.fromThrowable("failed to create forked session", ex))

  def cloneBranch(from: LoadedSession, cwd: Path, name: Option[String]): PsiError.Result[LoadedSession] =
    fork(from, cwd, from.leafId, name)

  def conversationWithoutSystem(conversation: Conversation): Conversation =
    Conversation(conversation.messages.filterNot(_.isInstanceOf[SystemMessage]))

  private def newSessionPath(cwd: Path): Path =
    val dir = dirFor(cwd)
    Files.createDirectories(dir)
    val stamp = LocalDateTime.now(ZoneOffset.UTC).format(stampFmt)
    dir.resolve(s"${stamp}_${java.util.UUID.randomUUID().toString.take(8)}.jsonl")

  private def appendSynced(path: Path, content: String): Unit =
    val channel = FileChannel.open(path, StandardOpenOption.WRITE, StandardOpenOption.APPEND)
    try
      val buffer = ByteBuffer.wrap(content.getBytes(StandardCharsets.UTF_8))
      while buffer.hasRemaining do channel.write(buffer)
      channel.force(true)
    finally channel.close()

  private def writeSynced(path: Path, content: String, createNew: Boolean): Unit =
    val options =
      if createNew then Array(StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE, StandardOpenOption.SYNC)
      else Array(StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE, StandardOpenOption.SYNC)
    val channel = FileChannel.open(path, options*)
    try
      val buffer = ByteBuffer.wrap(content.getBytes(StandardCharsets.UTF_8))
      while buffer.hasRemaining do channel.write(buffer)
      channel.force(true)
    finally channel.close()
