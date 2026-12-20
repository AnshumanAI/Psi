package psi.runtime

import psi.PsiError
import psi.graph.{Graph, TurnGraph}
import psi.resources.{PromptTemplate, PromptTemplates, Skill, Skills}
import psi.tools.{CodingTools, ToolMode}

import java.nio.file.Path

final case class ExpandCatalog(
    skills: Vector[Skill],
    templates: Vector[PromptTemplate]
):
  def skill(name: String): Option[Skill] =
    skills.find(_.name == name)

  def template(name: String): Option[PromptTemplate] =
    templates.find(_.name == name)

  def expand(input: String, cwd: Path = Path.of("."), mode: ToolMode = ToolMode.ReadOnly): PsiError.Result[String] =
    val trimmed = input.trim
    if trimmed.isEmpty then Left(PsiError.Protocol("empty prompt"))
    else if trimmed.startsWith("!!") then Left(PsiError.Protocol("!! is not supported; use your terminal instead"))
    else if trimmed.startsWith("!") then bang(cwd, trimmed.drop(1), mode)
    else if trimmed.startsWith("/skill:") then
      val rest         = trimmed.drop("/skill:".length).trim
      val (name, args) = splitName(rest)
      skill(name) match
        case None    => Left(PsiError.Protocol(s"unknown skill: $name"))
        case Some(s) => Right(Skills.expand(s, args))
    else if trimmed.startsWith("/") && !trimmed.startsWith("//") then
      val rest         = trimmed.drop(1)
      val (name, args) = splitName(rest)
      template(name) match
        case Some(t) => Right(PromptTemplates.expand(t, args))
        case None    => Right(trimmed)
    else Right(trimmed)

  private def bang(cwd: Path, command: String, mode: ToolMode): PsiError.Result[String] =
    CodingTools.run(cwd, command, mode) match
      case Left(err) => Left(PsiError.Tool(err))
      case Right(r)  => Right(Expand.describe(r))

  private def splitName(rest: String): (String, String) =
    val idx = rest.indexWhere(_.isWhitespace)
    if idx < 0 then (rest, "")
    else (rest.take(idx), rest.drop(idx + 1).trim)

object Expand:
  def describe(r: psi.tools.BashResult): String =
    s"""I ran: `${r.command}`
       |exit: ${r.exitCode}${if r.timedOut then " (timed out)" else ""}
       |stdout:
       |${r.stdout}
       |stderr:
       |${r.stderr}""".stripMargin

  def load(cwd: Path): ExpandCatalog =
    ExpandCatalog(Skills.load(cwd), PromptTemplates.load(cwd))

  def node(cwd: Path, mode: ToolMode = ToolMode.ReadOnly): Graph.Node[TurnGraph.TurnState] =
    val catalog = load(cwd)
    Graph.node { t =>
      if t.cancelled() then Left(PsiError.Cancelled())
      else catalog.expand(t.input, cwd, mode).map(in => t.copy(input = in))
    }
