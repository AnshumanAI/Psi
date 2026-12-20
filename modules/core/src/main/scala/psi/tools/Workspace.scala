package psi.tools

import java.nio.file.{Files, LinkOption, Path}
import scala.annotation.tailrec
import scala.util.Try

/** Scope direct file access to the workspace, including paths through links and junctions. */
final private[psi] class Workspace private (requestedRoot: Path, val root: Path):
  def resolve(raw: String): Either[String, Path] =
    if raw.isBlank then Left("path must not be empty")
    else
      Try {
        val input = requestedRoot.getFileSystem.getPath(raw)
        val path  = requestedRoot.resolve(input).normalize()
        val base  = if path.startsWith(requestedRoot) then requestedRoot else root
        if !path.startsWith(base) then Left(s"Access denied: $raw is outside the working directory")
        else
          val candidate = root.resolve(base.relativize(path))

          @tailrec
          def nearestExisting(p: Path): Path =
            if p != root && Files.notExists(p, LinkOption.NOFOLLOW_LINKS) then nearestExisting(p.getParent)
            else p

          val existing = nearestExisting(candidate)
          val real     = existing.toRealPath()
          if !real.startsWith(root) then Left(s"Access denied: $raw resolves outside the working directory")
          else Right(real.resolve(existing.relativize(candidate)))
      }.toEither.left.map(e => s"Cannot resolve path '$raw': ${e.getMessage}").flatten

private[psi] object Workspace:
  def open(cwd: Path): Either[String, Workspace] =
    val requested = cwd.toAbsolutePath.normalize()
    Try(requested.toRealPath()).toEither.left
      .map(e => s"Cannot resolve working directory: ${e.getMessage}")
      .flatMap { root =>
        Either.cond(Files.isDirectory(root), new Workspace(requested, root), s"Not a directory: $root")
      }
