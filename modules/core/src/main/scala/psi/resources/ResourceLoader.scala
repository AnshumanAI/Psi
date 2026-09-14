package psi.resources

import psi.session.SessionStore

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }

object ResourceLoader:
  val ContextFiles: Seq[String] = Seq("AGENTS.md", "PSI.md", "CLAUDE.md")
  val OverrideName              = "AGENTS.override.md"

  def searchDirs(cwd: Path): Vector[Path] =
    val home = SessionStore.homeDir
    val buf  = Vector.newBuilder[Path]
    buf += home
    var cur  = Option(cwd.toAbsolutePath.normalize())
    val chain = List.newBuilder[Path]
    var stop  = false
    while cur.isDefined && !stop do
      val dir = cur.get
      chain += dir
      if Files.exists(dir.resolve(".git")) then stop = true
      cur = Option(dir.getParent)
    buf ++= chain.result().reverse
    buf.result().distinct

  def loadFromDir(dir: Path): Seq[(String, String)] =
    val overridePath = dir.resolve(OverrideName)
    if Files.isRegularFile(overridePath) then Seq(label(dir, OverrideName) -> read(overridePath))
    else
      ContextFiles.flatMap { name =>
        val path = dir.resolve(name)
        if Files.isRegularFile(path) then Some(label(dir, name) -> read(path)) else None
      }

  def loadContextFiles(cwd: Path): Seq[(String, String)] =
    searchDirs(cwd).flatMap(loadFromDir)

  def systemAddition(cwd: Path): Option[String] =
    val files  = loadContextFiles(cwd)
    val skills = Skills.catalogXml(Skills.load(cwd))
    val parts  = List(
      Option.when(files.nonEmpty)(
        files.map { case (name, body) => s"## $name\n$body" }.mkString("Project context files:\n\n", "\n\n", "")
      ),
      Option.when(skills.nonEmpty)(s"Available skills. Use the read tool on the skill location when needed.\n$skills")
    ).flatten
    if parts.isEmpty then None else Some(parts.mkString("\n\n"))

  private def label(dir: Path, name: String): String =
    s"$dir/$name"

  private def read(path: Path): String =
    Files.readString(path, StandardCharsets.UTF_8)
