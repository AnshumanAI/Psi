package psi.cli

import org.scalatest.funsuite.AnyFunSuite
import psi.search.SearchBackend
import psi.tools.ToolMode

import java.nio.file.Files

class PsiCommandSpec extends AnyFunSuite:
  private val command = PsiCommand.command

  test("default tools are read-only and a stronger mode must be explicit") {
    assert(command.parse(Nil).toOption.get.toolMode == ToolMode.ReadOnly)
    assert(command.parse(Seq("--tools", "workspace")).toOption.get.toolMode == ToolMode.Workspace)
    assert(command.parse(Seq("--tools", "unknown")).isLeft)
  }

  test("conflicting modes and session selectors are rejected instead of being ignored") {
    Seq(
      Seq("--json"),
      Seq("--print", "hi", "--rpc"),
      Seq("--continue", "--session", "id"),
      Seq("--session", "id", "--fork", "id"),
      Seq("--no-session", "--resume"),
      Seq("--doctor", "--print", "hi")
    ).foreach(args => assert(command.parse(args).swap.toOption.exists(_.errors.nonEmpty), args.mkString(" ")))
  }

  test("help is not an argument error") {
    assert(command.parse(Seq("--help")).swap.toOption.exists(_.errors.isEmpty))
  }

  test("standalone search accepts a scope and Ollama is an explicit opt-in") {
    val keyword = command.parse(Seq("--search", "SessionStore")).toOption.get
    assert(keyword.searchQuery.contains("SessionStore"))
    assert(keyword.searchBackend == SearchBackend.Keyword)
    val hybrid = command
      .parse(
        Seq("--search", "restore a chat", "--search-path", "src", "--search-backend", "ollama")
      )
      .toOption
      .get
    assert(hybrid.searchPath.contains("src"))
    assert(hybrid.searchBackend == SearchBackend.Ollama)
    assert(command.parse(Seq("--rpc", "--search-backend", "ollama")).isRight)
    Seq(
      Seq("--search", " "),
      Seq("--search-path", "src"),
      Seq("--search", "topic", "--search-backend", "cloud"),
      Seq("--search", "topic", "--provider", "openrouter-main"),
      Seq("--search", "topic", "--print", "hi"),
      Seq("--search", "topic", "--tools", "shell"),
      Seq("--search", "topic", "--session", "id")
    ).foreach(args => assert(command.parse(args).isLeft, args.mkString(" ")))
  }

  test("doctor reports readiness without exposing credential values") {
    val cwd        = Files.createTempDirectory("psi-doctor-")
    val options    = command.parse(Seq("--doctor", "--provider", "openai-main")).toOption.get
    val configured = Doctor.inspect(cwd, options, Map("OPENAI_API_KEY" -> "test-credential", "PSI_PROVIDER" -> "nope"))
    assert(configured.ready)
    assert(configured.lines.exists(_.contains("openai-main")))
    assert(!configured.lines.mkString.contains("test-credential"))
    val missing = Doctor.inspect(cwd, options, Map.empty)
    assert(!missing.ready)
    assert(missing.lines.exists(_.contains("missing OPENAI_API_KEY")))
    assert(!Files.exists(cwd.resolve(".psi")))
  }
