package psi.tools

import org.llm4s.toolapi.*
import org.llm4s.toolapi.builtin.filesystem.{ FileConfig, WriteConfig }
import org.llm4s.types.Result as LlmResult
import psi.PsiError
import upickle.default.*

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path, Paths, StandardOpenOption }
import java.util.concurrent.TimeUnit
import scala.util.Try

final case class ReadResult(path: String, content: String, truncated: Boolean)
object ReadResult:
  given ReadWriter[ReadResult] = macroRW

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
  private val MaxReadBytes  = 512 * 1024
  private val MaxWriteBytes = 2 * 1024 * 1024
  private val MaxBashOut    = 100_000
  private val BashTimeoutMs = 30_000L

  def create(cwd: Path): PsiError.Result[ToolRegistry] =
    val root = cwd.toAbsolutePath.normalize()
    for
      read  <- readTool(root)
      write <- writeTool(root)
      edit  <- editTool(root)
      bash  <- bashTool(root)
    yield new ToolRegistry(Seq(read, write, edit, bash))

  private def readTool(root: Path): PsiError.Result[ToolFunction[Map[String, Any], ReadResult]] =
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
          path <- resolve(root, raw)
          _    <- allowRead(root, path)
          out  <- readFile(path)
        yield out
      }.buildSafe()
    )

  private def writeTool(root: Path): PsiError.Result[ToolFunction[Map[String, Any], WriteResult]] =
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
          path    <- resolve(root, raw)
          _       <- allowWrite(root, path)
          out     <- writeFile(path, content)
        yield out
      }.buildSafe()
    )

  private def editTool(root: Path): PsiError.Result[ToolFunction[Map[String, Any], EditResult]] =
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
          raw     <- ex.getString("path")
          oldStr  <- ex.getString("old_string")
          newStr  <- ex.getString("new_string")
          path    <- resolve(root, raw)
          _       <- allowWrite(root, path)
          out     <- editFile(path, oldStr, newStr)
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
          out     <- runCommand(root, command)
        yield out
      }.buildSafe()
    )

  private def resolve(root: Path, raw: String): Either[String, Path] =
    Try {
      val p = Paths.get(raw)
      val abs = if p.isAbsolute then p else root.resolve(p)
      abs.toAbsolutePath.normalize()
    }.toEither.left.map(e => s"Invalid path: ${e.getMessage}")

  private def allowRead(root: Path, path: Path): Either[String, Unit] =
    val cfg = FileConfig(allowedPaths = Some(Seq(root.toString)))
    if cfg.isPathAllowed(path) then Right(())
    else Left(s"Access denied: $path is outside the working directory")

  private def allowWrite(root: Path, path: Path): Either[String, Unit] =
    val cfg = WriteConfig(allowedPaths = Seq(root.toString), allowOverwrite = true)
    if cfg.isPathAllowed(path) then Right(())
    else Left(s"Access denied: $path is outside the working directory")

  private def readFile(path: Path): Either[String, ReadResult] =
    if !Files.exists(path) then Left(s"File not found: $path")
    else if !Files.isRegularFile(path) then Left(s"Not a regular file: $path")
    else
      Try {
        val size = Files.size(path)
        if size > MaxReadBytes then
          val bytes = Files.readAllBytes(path).take(MaxReadBytes)
          ReadResult(path.toString, new String(bytes, StandardCharsets.UTF_8), truncated = true)
        else ReadResult(path.toString, Files.readString(path, StandardCharsets.UTF_8), truncated = false)
      }.toEither.left.map(e => s"Failed to read: ${e.getMessage}")

  private def writeFile(path: Path, content: String): Either[String, WriteResult] =
    val bytes = content.getBytes(StandardCharsets.UTF_8)
    if bytes.length > MaxWriteBytes then Left(s"Content too large (${bytes.length} bytes)")
    else
      Try {
        Option(path.getParent).foreach(parent => Files.createDirectories(parent))
        Files.write(path, bytes, StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING)
        WriteResult(path.toString, bytes.length.toLong)
      }.toEither.left.map(e => s"Failed to write: ${e.getMessage}")

  def editFile(path: Path, oldString: String, newString: String): Either[String, EditResult] =
    if oldString.isEmpty then Left("old_string must not be empty")
    else if !Files.exists(path) then Left(s"File not found: $path")
    else
      Try(Files.readString(path, StandardCharsets.UTF_8)).toEither.left
        .map(e => s"Failed to read: ${e.getMessage}")
        .flatMap { original =>
          val count = countOccurrences(original, oldString)
          if count == 0 then Left("old_string not found in file")
          else if count > 1 then Left(s"old_string matched $count times; it must be unique")
          else writeFile(path, original.replace(oldString, newString)).map(_ => EditResult(path.toString, 1))
        }

  private def countOccurrences(haystack: String, needle: String): Int =
    if needle.isEmpty then 0
    else
      var i     = 0
      var count = 0
      while
        val idx = haystack.indexOf(needle, i)
        if idx >= 0 then
          count += 1
          i = idx + needle.length
          true
        else false
      do ()
      count

  def run(root: Path, command: String): Either[String, BashResult] =
    runCommand(root, command)

  private def runCommand(root: Path, command: String): Either[String, BashResult] =
    val trimmed = command.trim
    if trimmed.isEmpty then Left("command must not be empty")
    else
      Try {
        val tokens =
          if isWindows then Seq("cmd.exe", "/c", trimmed)
          else Seq("bash", "-lc", trimmed)
        val pb = new ProcessBuilder(tokens*)
          .directory(root.toFile)
          .redirectErrorStream(false)
        val proc      = pb.start()
        val stdoutBuf = new StringBuilder
        val stderrBuf = new StringBuilder
        val outThread = Thread(() => drain(proc.getInputStream, stdoutBuf, MaxBashOut))
        val errThread = Thread(() => drain(proc.getErrorStream, stderrBuf, MaxBashOut))
        outThread.start()
        errThread.start()
        val finished = proc.waitFor(BashTimeoutMs, TimeUnit.MILLISECONDS)
        val timedOut =
          if finished then false
          else
            proc.destroyForcibly()
            true
        outThread.join(500)
        errThread.join(500)
        val code = if timedOut then -1 else proc.exitValue()
        BashResult(trimmed, code, stdoutBuf.toString, stderrBuf.toString, timedOut)
      }.toEither.left.map(e => s"Failed to run command: ${e.getMessage}")

  private def drain(in: java.io.InputStream, buf: StringBuilder, max: Int): Unit =
    val bytes = in.readAllBytes()
    val text  = new String(bytes, StandardCharsets.UTF_8)
    if text.length > max then buf.append(text.take(max)).append("\n... (truncated)")
    else buf.append(text)

  private def isWindows: Boolean =
    sys.props.getOrElse("os.name", "").toLowerCase.contains("win")

  private def toPsi[A](result: LlmResult[A]): PsiError.Result[A] =
    result.left.map(err => PsiError.Tool(err.formatted))
