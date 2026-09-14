package psi.resources

import psi.session.SessionStore

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import scala.jdk.CollectionConverters.*
import scala.util.Try

final case class PromptTemplate(
  name: String,
  description: String,
  body: String,
  path: Path
)

object PromptTemplates:
  def roots(cwd: Path): Vector[Path] =
    val home = SessionStore.homeDir.resolve("prompts")
    val proj = cwd.toAbsolutePath.normalize().resolve(".psi").resolve("prompts")
    Vector(home, proj).filter(Files.isDirectory(_))

  def load(cwd: Path): Vector[PromptTemplate] =
    val seen = scala.collection.mutable.Set.empty[String]
    roots(cwd).flatMap(loadDir).flatMap { t =>
      if seen.add(t.name) then Some(t) else None
    }

  def expand(template: PromptTemplate, args: String): String =
    val parts = tokenize(args)
    substitute(template.body, parts)

  private def loadDir(dir: Path): Vector[PromptTemplate] =
    Try {
      Files.list(dir).iterator().asScala
        .filter(p => Files.isRegularFile(p) && p.getFileName.toString.toLowerCase.endsWith(".md"))
        .toVector
        .flatMap(loadFile)
    }.getOrElse(Vector.empty)

  private def loadFile(path: Path): Option[PromptTemplate] =
    Try(Files.readString(path, StandardCharsets.UTF_8)).toOption.map { text =>
      val doc  = Frontmatter.parse(text)
      val name = path.getFileName.toString.replaceFirst("(?i)\\.md$", "")
      val desc = doc.get("description").orElse(firstLine(doc.body)).getOrElse(name)
      PromptTemplate(name, desc, doc.body, path)
    }

  private def firstLine(body: String): Option[String] =
    body.linesIterator.map(_.trim).find(_.nonEmpty)

  private def tokenize(args: String): Vector[String] =
    val trimmed = args.trim
    if trimmed.isEmpty then Vector.empty
    else
      val buf   = Vector.newBuilder[String]
      val cur   = new StringBuilder
      var quote = false
      trimmed.foreach { ch =>
        ch match
          case '"' => quote = !quote
          case ' ' if !quote =>
            if cur.nonEmpty then
              buf += cur.toString
              cur.clear()
          case _ => cur.append(ch)
      }
      if cur.nonEmpty then buf += cur.toString
      buf.result()

  private def substitute(body: String, parts: Vector[String]): String =
    val all = parts.mkString(" ")
    val withDefaults = "\\$\\{(\\d+|@|ARGUMENTS):-([^}]*)\\}".r.replaceAllIn(
      body,
      m =>
        m.group(1) match
          case "@" | "ARGUMENTS" =>
            if all.isEmpty then java.util.regex.Matcher.quoteReplacement(m.group(2)) else java.util.regex.Matcher.quoteReplacement(all)
          case n =>
            val i = n.toInt
            parts.lift(i - 1).getOrElse(m.group(2))
    )
    val sliced = "\\$\\{@:(\\d+)(?::(\\d+))?\\}".r.replaceAllIn(
      withDefaults,
      m =>
        val start = m.group(1).toInt - 1
        val slice =
          Option(m.group(2)) match
            case Some(len) => parts.drop(start).take(len.toInt)
            case None      => parts.drop(start)
        java.util.regex.Matcher.quoteReplacement(slice.mkString(" "))
    )
    sliced
      .replace("$@", all)
      .replace("$ARGUMENTS", all)
      .replace("$1", parts.lift(0).getOrElse(""))
      .replace("$2", parts.lift(1).getOrElse(""))
      .replace("$3", parts.lift(2).getOrElse(""))
      .replace("$4", parts.lift(3).getOrElse(""))
      .replace("$5", parts.lift(4).getOrElse(""))
