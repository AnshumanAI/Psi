package psi.resources

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }

object ResourceLoader:
  val ContextFiles: Seq[String] = Seq("AGENTS.md", "PSI.md", "CLAUDE.md")

  def loadContextFiles(cwd: Path): Seq[(String, String)] =
    ContextFiles.flatMap { name =>
      val path = cwd.resolve(name)
      if Files.isRegularFile(path) then
        Some(name -> Files.readString(path, StandardCharsets.UTF_8))
      else None
    }

  def systemAddition(cwd: Path): Option[String] =
    val files = loadContextFiles(cwd)
    if files.isEmpty then None
    else
      Some(
        files
          .map { case (name, body) => s"## $name\n$body" }
          .mkString("Project context files:\n\n", "\n\n", "")
      )
