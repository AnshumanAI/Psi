package psi.resources

import psi.PsiError
import psi.tools.Workspace

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
import scala.util.Using

object ProjectMemory:
  val RelativePath                = ".psi/memory.md"
  private[resources] val MaxBytes = 16 * 1024

  def read(cwd: Path): PsiError.Result[Option[String]] =
    for
      workspace <- Workspace.open(cwd).left.map(PsiError.Config.apply)
      path      <- workspace.resolve(RelativePath).left.map(PsiError.Config.apply)
      notes     <- readNotes(path)
    yield notes

  private def readNotes(path: Path): PsiError.Result[Option[String]] =
    if Files.notExists(path, LinkOption.NOFOLLOW_LINKS) then Right(None)
    else if !Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then
      Left(PsiError.Config(s"$RelativePath is not a regular file"))
    else
      Using(Files.newInputStream(path, LinkOption.NOFOLLOW_LINKS)) { input =>
        val bytes = input.readNBytes(MaxBytes + 1)
        val text  = new String(bytes, 0, math.min(bytes.length, MaxBytes), UTF_8).stripPrefix("\uFEFF").trim
        val body  = if bytes.length > MaxBytes then s"$text\n\n[Project memory truncated at 16 KiB.]" else text
        Option.when(body.nonEmpty)(body)
      }.toEither.left.map(ex => PsiError.fromThrowable(s"could not read $RelativePath", ex))
