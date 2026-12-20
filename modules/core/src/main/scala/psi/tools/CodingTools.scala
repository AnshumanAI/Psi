package psi.tools

import org.llm4s.toolapi.*
import org.llm4s.types.Result as LlmResult
import psi.PsiError
import psi.search.{CodeSearch, SearchBackend, SearchResult}
import upickle.default.*

import java.io.{ByteArrayOutputStream, InputStream}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, LinkOption, Path, StandardOpenOption}
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}
import scala.util.control.NonFatal

final case class ReadResult(path: String, content: String, truncated: Boolean)
object ReadResult:
  given ReadWriter[ReadResult] = macroRW

final case class DirectoryItem(name: String, directory: Boolean)
object DirectoryItem:
  given ReadWriter[DirectoryItem] = macroRW

final case class ListResult(path: String, entries: Vector[DirectoryItem], truncated: Boolean)
object ListResult:
  given ReadWriter[ListResult] = macroRW

final case class WriteResult(path: String, bytesWritten: Long)
object WriteResult:
  given ReadWriter[WriteResult] = macroRW

final case class EditResult(path: String, replacements: Int)
object EditResult:
  given ReadWriter[EditResult] = macroRW

final case class BashResult(
    command: String,
    exitCode: Int,
    stdout: String,
    stderr: String,
    timedOut: Boolean
)
object BashResult:
  given ReadWriter[BashResult] = macroRW

object CodingTools:
  private val MaxDirectoryItems = 200
  private val MaxReadBytes      = 512 * 1024
  private val MaxWriteBytes     = 2 * 1024 * 1024
  private val MaxBashOut        = 100_000
  private val BashTimeoutMs     = 30_000L

  def create(
      cwd: Path,
      mode: ToolMode = ToolMode.ReadOnly,
      searchBackend: SearchBackend = SearchBackend.Keyword
  ): PsiError.Result[ToolRegistry] =
    for
      workspace <- Workspace.open(cwd).left.map(PsiError.Tool.apply)
      read      <- readTool(workspace)
      list      <- listTool(workspace)
      search    <- searchTool(CodeSearch.inWorkspace(workspace, searchBackend))
      edits <-
        if mode.canWrite then
          for
            write <- writeTool(workspace)
            edit  <- editTool(workspace)
          yield Seq(write, edit)
        else Right(Seq.empty)
      shell <- if mode.canShell then bashTool(workspace.root).map(Seq(_)) else Right(Seq.empty)
    yield new ToolRegistry(Seq(read, list, search) ++ edits ++ shell)

  private def searchTool(search: CodeSearch): PsiError.Result[ToolFunction[Map[String, Any], SearchResult]] =
    val schema = Schema
      .`object`[Map[String, Any]]("Find relevant code or documentation")
      .withProperty(Schema.property("query", Schema.string("A code identifier, error phrase, or description"), true))
      .withProperty(Schema.property("path", Schema.string("Optional workspace-relative directory or file"), false))
    toPsi(
      ToolBuilder[Map[String, Any], SearchResult](
        "search_code",
        "Find relevant workspace source or docs. Returns ranked paths, line ranges and short previews. " +
          "Use this to locate code before calling read; narrow the optional path if results are partial.",
        schema
      ).withHandler { ex =>
        for
          query <- ex.getString("query")
          path  <- ex.getOptionalString("path").left.map(_.getMessage)
          out   <- search.search(query, path)
        yield out
      }.buildSafe()
    )

  private def listTool(workspace: Workspace): PsiError.Result[ToolFunction[Map[String, Any], ListResult]] =
    val schema = Schema
      .`object`[Map[String, Any]]("List a directory")
      .withProperty(Schema.property("path", Schema.string("Directory relative to the workspace; use . for its root")))
    toPsi(
      ToolBuilder[Map[String, Any], ListResult](
        "ls",
        "List a workspace directory without running a command.",
        schema
      ).withHandler { ex =>
        for
          raw  <- ex.getString("path")
          path <- workspace.resolve(raw)
          out  <- listDirectory(path)
        yield out
      }.buildSafe()
    )

  private def listDirectory(path: Path): Either[String, ListResult] =
    if !Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then Left(s"Not a directory: $path")
    else
      Using(Files.list(path)) { paths =>
        val sample = paths.iterator().asScala.take(MaxDirectoryItems + 1).toVector
        val entries = sample
          .take(MaxDirectoryItems)
          .map { entry =>
            DirectoryItem(entry.getFileName.toString, Files.isDirectory(entry, LinkOption.NOFOLLOW_LINKS))
          }
          .sortBy(_.name)
        ListResult(path.toString, entries, sample.size > MaxDirectoryItems)
      }.toEither.left.map(e => s"Failed to list directory: ${e.getMessage}")

  private def readTool(workspace: Workspace): PsiError.Result[ToolFunction[Map[String, Any], ReadResult]] =
    val schema = Schema
      .`object`[Map[String, Any]]("Read a file")
      .withProperty(Schema.property("path", Schema.string("Path relative to the working directory, or absolute")))
    toPsi(
      ToolBuilder[Map[String, Any], ReadResult](
        "read",
        "Read a text file from the working directory. Prefer relative paths.",
        schema
      ).withHandler { ex =>
        for
          raw  <- ex.getString("path")
          path <- workspace.resolve(raw)
          out  <- readFile(path)
        yield out
      }.buildSafe()
    )

  private def writeTool(workspace: Workspace): PsiError.Result[ToolFunction[Map[String, Any], WriteResult]] =
    val schema = Schema
      .`object`[Map[String, Any]]("Write a file")
      .withProperty(Schema.property("path", Schema.string("Path relative to the working directory, or absolute")))
      .withProperty(Schema.property("content", Schema.string("Full file contents to write")))
    toPsi(
      ToolBuilder[Map[String, Any], WriteResult](
        "write",
        "Create or overwrite a text file in the working directory.",
        schema
      ).withHandler { ex =>
        for
          raw     <- ex.getString("path")
          content <- ex.getString("content")
          path    <- workspace.resolve(raw)
          out     <- writeFile(path, content)
        yield out
      }.buildSafe()
    )

  private def editTool(workspace: Workspace): PsiError.Result[ToolFunction[Map[String, Any], EditResult]] =
    val schema = Schema
      .`object`[Map[String, Any]]("Edit a file")
      .withProperty(Schema.property("path", Schema.string("Path relative to the working directory, or absolute")))
      .withProperty(Schema.property("old_string", Schema.string("Exact text to replace (must be unique in the file)")))
      .withProperty(Schema.property("new_string", Schema.string("Replacement text")))
    toPsi(
      ToolBuilder[Map[String, Any], EditResult](
        "edit",
        "Replace a unique string in a file. old_string must appear exactly once.",
        schema
      ).withHandler { ex =>
        for
          raw    <- ex.getString("path")
          oldStr <- ex.getString("old_string")
          newStr <- ex.getString("new_string")
          path   <- workspace.resolve(raw)
          out    <- editFile(path, oldStr, newStr)
        yield out
      }.buildSafe()
    )

  private def bashTool(root: Path): PsiError.Result[ToolFunction[Map[String, Any], BashResult]] =
    val schema = Schema
      .`object`[Map[String, Any]]("Run a command")
      .withProperty(Schema.property("command", Schema.string("Command to run in the working directory")))
    toPsi(
      ToolBuilder[Map[String, Any], BashResult](
        "bash",
        "Run a shell command in the working directory. On Windows this uses cmd.exe /c.",
        schema
      ).withHandler { ex =>
        for
          command <- ex.getString("command")
          out     <- run(root, command, ToolMode.Shell)
        yield out
      }.buildSafe()
    )

  private def readBytes(path: Path, maxBytes: Int): Array[Byte] =
    Using.resource(Files.newInputStream(path, LinkOption.NOFOLLOW_LINKS))(_.readNBytes(maxBytes + 1))

  private def readFile(path: Path): Either[String, ReadResult] =
    if !Files.exists(path) then Left(s"File not found: $path")
    else if !Files.isRegularFile(path) then Left(s"Not a regular file: $path")
    else
      Try {
        val bytes  = readBytes(path, MaxReadBytes)
        val length = math.min(bytes.length, MaxReadBytes)
        ReadResult(path.toString, new String(bytes, 0, length, StandardCharsets.UTF_8), bytes.length > MaxReadBytes)
      }.toEither.left.map(e => s"Failed to read: ${e.getMessage}")

  private def writeFile(path: Path, content: String): Either[String, WriteResult] =
    val bytes = content.getBytes(StandardCharsets.UTF_8)
    if bytes.length > MaxWriteBytes then Left(s"Content too large (${bytes.length} bytes)")
    else
      Try {
        Option(path.getParent).foreach(parent => Files.createDirectories(parent))
        Files.write(
          path,
          bytes,
          StandardOpenOption.CREATE,
          StandardOpenOption.WRITE,
          StandardOpenOption.TRUNCATE_EXISTING,
          LinkOption.NOFOLLOW_LINKS
        )
        WriteResult(path.toString, bytes.length.toLong)
      }.toEither.left.map(e => s"Failed to write: ${e.getMessage}")

  def editFile(path: Path, oldString: String, newString: String): Either[String, EditResult] =
    if oldString.isEmpty then Left("old_string must not be empty")
    else if !Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then Left(s"Not a regular file: $path")
    else
      Try {
        val bytes = readBytes(path, MaxWriteBytes)
        if bytes.length > MaxWriteBytes then Left(s"File too large to edit (limit is $MaxWriteBytes bytes)")
        else Right(StandardCharsets.UTF_8.newDecoder().decode(ByteBuffer.wrap(bytes)).toString)
      }.toEither.left
        .map(e => s"Failed to read: ${e.getMessage}")
        .flatten
        .flatMap { original =>
          val start = original.indexOf(oldString)
          if start < 0 then Left("old_string not found in file")
          else if original.indexOf(oldString, start + 1) >= 0 then Left("old_string must be unique")
          else
            val updated = original.take(start) + newString + original.drop(start + oldString.length)
            writeFile(path, updated).map(_ => EditResult(path.toString, 1))
        }

  private[psi] def run(root: Path, command: String, mode: ToolMode): Either[String, BashResult] =
    if mode.canShell then runCommand(root, command)
    else Left("Shell access is disabled. Start Psi with --tools shell in a trusted workspace to enable it.")

  private[tools] def runCommand(
      root: Path,
      command: String,
      timeoutMs: Long = BashTimeoutMs,
      maxOutputBytes: Int = MaxBashOut
  ): Either[String, BashResult] =
    val trimmed = command.trim
    if trimmed.isEmpty then Left("command must not be empty")
    else
      try
        val tokens =
          if isWindows then Seq("cmd.exe", "/d", "/c", trimmed)
          else Seq("bash", "-c", trimmed)
        val proc = new ProcessBuilder(tokens*).directory(root.toFile).start()
        try
          proc.getOutputStream.close()
          val stdout   = new Capture(proc.getInputStream, maxOutputBytes)
          val stderr   = new Capture(proc.getErrorStream, maxOutputBytes)
          val timedOut = !proc.waitFor(timeoutMs, TimeUnit.MILLISECONDS)
          if timedOut then stopProcess(proc)
          val exitCode = if timedOut then -1 else proc.exitValue()
          Right(BashResult(trimmed, exitCode, stdout.result(), stderr.result(), timedOut))
        finally if proc.isAlive then stopProcess(proc)
      catch
        case _: InterruptedException =>
          Thread.currentThread().interrupt()
          Left("Command interrupted")
        case NonFatal(e) => Left(s"Failed to run command: ${e.getMessage}")

  private def stopProcess(proc: Process): Unit =
    Using.resource(proc.descendants())(_.forEach(h => h.destroyForcibly(): Unit))
    proc.destroyForcibly()
    ()

  final private class Capture(in: InputStream, maxBytes: Int):
    private val bytes     = new ByteArrayOutputStream()
    private val lock      = new AnyRef
    private var truncated = false
    private val reader = new Thread(
      () => {
        // Keep draining after the cap so a verbose command cannot block on a full pipe.
        Using(in) { stream =>
          val chunk = new Array[Byte](8192)
          var count = stream.read(chunk)
          while count != -1 do
            lock.synchronized {
              val kept = math.min(count, maxBytes - bytes.size())
              bytes.write(chunk, 0, kept)
              if kept < count then truncated = true
            }
            count = stream.read(chunk)
        }
        ()
      },
      "psi-shell-output"
    )
    reader.setDaemon(true)
    reader.start()

    def result(): String =
      reader.join(500)
      lock.synchronized {
        val text = bytes.toString(StandardCharsets.UTF_8)
        if truncated then s"$text\n... (truncated)"
        else if reader.isAlive then s"$text\n... (output incomplete)"
        else text
      }

  private def isWindows: Boolean =
    sys.props.getOrElse("os.name", "").startsWith("Windows")

  private def toPsi[A](result: LlmResult[A]): PsiError.Result[A] =
    result.left.map(err => PsiError.Tool(err.formatted))
