package psi.resources

import psi.session.SessionStore

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import scala.jdk.CollectionConverters.*
import scala.util.Try

final case class Skill(
  name: String,
  description: String,
  body: String,
  dir: Path,
  disableModelInvocation: Boolean
)

object Skills:
  private val NamePattern = "^[a-z0-9]+(?:-[a-z0-9]+)*$".r

  def roots(cwd: Path): Vector[Path] =
    val home   = SessionStore.homeDir
    val user   = Path.of(sys.props.getOrElse("user.home", "."))
    val extras = ResourceLoader.searchDirs(cwd).flatMap { dir =>
      Vector(dir.resolve(".psi").resolve("skills"), dir.resolve(".agents").resolve("skills"))
    }
    (Vector(
      home.resolve("skills"),
      user.resolve(".agents").resolve("skills")
    ) ++ extras).distinct.filter(Files.isDirectory(_))

  def load(cwd: Path): Vector[Skill] =
    val seen = scala.collection.mutable.Set.empty[String]
    roots(cwd).flatMap(discover).flatMap { skill =>
      if seen.add(skill.name) then Some(skill) else None
    }

  def discover(root: Path): Vector[Skill] =
    val fromDirs = skillFiles(root).flatMap(loadFile)
    val fromRoot =
      if Files.isDirectory(root) then
        listed(root).filter(p => p.getFileName.toString.toLowerCase.endsWith(".md") && p.getFileName.toString != "SKILL.md")
          .flatMap(loadFile)
      else Vector.empty
    fromDirs ++ fromRoot

  def catalogXml(skills: Seq[Skill]): String =
    val visible = skills.filterNot(_.disableModelInvocation)
    if visible.isEmpty then ""
    else
      visible
        .map { s =>
          s"""  <skill>
             |    <name>${escape(s.name)}</name>
             |    <description>${escape(s.description)}</description>
             |    <location>${escape(s.dir.toString)}</location>
             |  </skill>""".stripMargin
        }
        .mkString("<available-skills>\n", "\n", "\n</available-skills>")

  def expand(skill: Skill, args: String): String =
    val user = if args.isBlank then "" else s"\n\nUser: $args"
    s"""Follow this skill (${skill.dir}):
       |
       |${skill.body}$user""".stripMargin

  def validName(name: String): Boolean =
    name.length <= 64 && NamePattern.matches(name)

  private def skillFiles(root: Path): Vector[Path] =
    if !Files.isDirectory(root) then Vector.empty
    else
      val stream = Files.walk(root)
      try
        stream.iterator().asScala
          .filter(p => Files.isRegularFile(p) && p.getFileName.toString == "SKILL.md")
          .toVector
      finally stream.close()

  private def listed(root: Path): Vector[Path] =
    Try {
      Files.list(root).iterator().asScala.filter(Files.isRegularFile(_)).toVector
    }.getOrElse(Vector.empty)

  private def loadFile(path: Path): Option[Skill] =
    Try(Files.readString(path, StandardCharsets.UTF_8)).toOption.flatMap { text =>
      val doc  = Frontmatter.parse(text)
      val desc = doc.get("description")
      val name = doc.get("name").orElse(Some(path.getParent.getFileName.toString)).filter(validName)
      (name, desc) match
        case (Some(n), Some(d)) =>
          Some(
            Skill(
              name = n,
              description = d.take(1024),
              body = doc.body,
              dir = Option(path.getParent).getOrElse(path),
              disableModelInvocation = doc.get("disable-model-invocation").contains("true")
            )
          )
        case _ => None
    }

  private def escape(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
