package psi.resources

import org.scalatest.funsuite.AnyFunSuite
import psi.PsiError
import psi.runtime.ExpandCatalog
import psi.tools.ToolMode

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class ExpandSpec extends AnyFunSuite:

  test("frontmatter splits fields from body") {
    val doc = Frontmatter.parse(
      """---
        |name: pdf-tools
        |description: Work with PDFs
        |---
        |# PDF
        |Use scripts/extract.sh
        |""".stripMargin
    )
    assert(doc.get("name").contains("pdf-tools"))
    assert(doc.body.contains("extract.sh"))
  }

  test("bang commands require explicit shell access") {
    val cat = ExpandCatalog(Vector.empty, Vector.empty)
    val cwd = Files.createTempDirectory("psi-bang-")
    assert(cat.expand("!echo hello", cwd).left.toOption.exists(_.formatted.contains("--tools shell")))
    assert(cat.expand("!echo hello", cwd, ToolMode.Workspace).isLeft)
  }

  test("discovers SKILL.md under a skills root") {
    val root = Files.createTempDirectory("psi-skills-")
    val dir  = Files.createDirectories(root.resolve("pdf-tools"))
    Files.writeString(
      dir.resolve("SKILL.md"),
      """---
        |name: pdf-tools
        |description: Extract text from PDFs
        |---
        |Run ./extract.sh
        |""".stripMargin,
      StandardCharsets.UTF_8
    )
    val skills = Skills.discover(root)
    assert(skills.map(_.name) == Vector("pdf-tools"))
    assert(skills.head.description.contains("Extract text"))
  }

  test("expand /skill and /template") {
    val skill = Skill("pdf-tools", "pdf", "Run extract.sh", Path.of("pdf-tools"), false)
    val tmpl  = PromptTemplate("review", "review changes", "Review $1 with $@", Path.of("review.md"))
    val cat   = ExpandCatalog(Vector(skill), Vector(tmpl))
    cat.expand("/skill:pdf-tools tables") match
      case Right(text) =>
        assert(text.contains("Run extract.sh"))
        assert(text.contains("User: tables"))
      case other => fail(s"unexpected $other")
    assert(cat.expand("/review Button extra") == Right("Review Button with Button extra"))
  }

  test("unknown skill is a protocol error") {
    val cat = ExpandCatalog(Vector.empty, Vector.empty)
    cat.expand("/skill:nope") match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("unknown skill"))
      case other                        => fail(s"unexpected $other")
  }

  test("bang expands command output into the prompt") {
    val cat = ExpandCatalog(Vector.empty, Vector.empty)
    val cwd = Files.createTempDirectory("psi-bang-")
    cat.expand("!echo hello", cwd, ToolMode.Shell) match
      case Right(text) =>
        assert(text.contains("I ran:"))
        assert(text.toLowerCase.contains("hello"))
        assert(text.contains("exit:"))
      case other => fail(s"unexpected $other")
  }

  test("silent !! is a protocol error for the expand path") {
    val cat = ExpandCatalog(Vector.empty, Vector.empty)
    cat.expand("!!echo hello") match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("!!"))
      case other                        => fail(s"unexpected $other")
  }

  test("template default arguments") {
    val tmpl = PromptTemplate("sum", "summarize", "Write ${1:-7} bullets", Path.of("sum.md"))
    val cat  = ExpandCatalog(Vector.empty, Vector(tmpl))
    assert(cat.expand("/sum") == Right("Write 7 bullets"))
    assert(cat.expand("/sum 3") == Right("Write 3 bullets"))
  }
