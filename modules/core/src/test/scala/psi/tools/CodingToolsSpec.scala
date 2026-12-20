package psi.tools

import org.llm4s.toolapi.ToolCallRequest
import org.scalatest.funsuite.AnyFunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class CodingToolsSpec extends AnyFunSuite:

  test("editFile replaces a unique string") {
    val dir  = Files.createTempDirectory("psi-edit-")
    val file = dir.resolve("a.txt")
    Files.writeString(file, "hello world", StandardCharsets.UTF_8)
    val result = CodingTools.editFile(file, "world", "psi")
    assert(result == Right(EditResult(file.toString, 1)))
    assert(Files.readString(file) == "hello psi")
  }

  test("editFile rejects non-unique matches") {
    val dir  = Files.createTempDirectory("psi-edit-")
    val file = dir.resolve("a.txt")
    Files.writeString(file, "aa aa", StandardCharsets.UTF_8)
    assert(CodingTools.editFile(file, "aa", "b").isLeft)
  }

  test("tools stay inside cwd") {
    val dir      = Files.createTempDirectory("psi-tools-")
    val registry = CodingTools.create(dir).fold(err => fail(err.formatted), identity)
    val outside  = Files.createTempFile("psi-outside-", ".txt")
    val req      = ToolCallRequest("read", ujson.Obj("path" -> outside.toString))
    val res      = registry.execute(req)
    assert(res.isLeft)
  }

  test("overlapping exact edit matches are ambiguous") {
    val path = Files.createTempFile("psi-edit-overlap-", ".txt")
    Files.writeString(path, "aaa")
    assert(CodingTools.editFile(path, "aa", "b").isLeft)
    assert(Files.readString(path) == "aaa")
  }

  test("only shell mode exposes the shell, and default mode can only inspect files") {
    val dir  = Files.createTempDirectory("psi-tools-")
    val file = dir.resolve("test.txt")
    Files.writeString(file, "original")
    val read  = ToolCallRequest("read", ujson.Obj("path" -> "test.txt"))
    val write = ToolCallRequest("write", ujson.Obj("path" -> "test.txt", "content" -> "changed"))
    val shell = ToolCallRequest("bash", ujson.Obj("command" -> "echo hello"))
    val ro    = CodingTools.create(dir).toOption.get
    assert(ro.execute(read).isRight)
    val listed = ro.execute(ToolCallRequest("ls", ujson.Obj("path" -> "."))).fold(err => fail(err.toString), identity)
    assert(listed("entries").arr.map(_("name").str).toVector == Vector("test.txt"))
    assert(ro.execute(write).isLeft)
    assert(ro.execute(shell).isLeft)
    assert(Files.readString(file) == "original")

    val workspace = CodingTools.create(dir, ToolMode.Workspace).toOption.get
    assert(workspace.execute(write).isRight)
    assert(workspace.execute(shell).isLeft)
    assert(Files.readString(file) == "changed")
    assert(CodingTools.create(dir, ToolMode.Shell).toOption.get.execute(shell).isRight)
  }

  test("directory listings are scoped to the workspace and capped") {
    val dir = Files.createTempDirectory("psi-list-")
    for i <- 1 to 201 do Files.createFile(dir.resolve(s"file-$i"))
    val registry = CodingTools.create(dir).toOption.get
    val result =
      registry.execute(ToolCallRequest("ls", ujson.Obj("path" -> "."))).fold(err => fail(err.toString), identity)
    assert(result("entries").arr.size == 200)
    assert(result("truncated").bool)
    assert(registry.execute(ToolCallRequest("ls", ujson.Obj("path" -> ".."))).isLeft)
  }

  test("read-only mode exposes scoped code search without shell access") {
    val dir = Files.createTempDirectory("psi-search-tool-")
    Files.writeString(Files.createDirectory(dir.resolve("src")).resolve("Anchor.scala"), "object SourceAnchor")
    Files.writeString(dir.resolve("Another.scala"), "object SourceAnchor")
    val tools                    = CodingTools.create(dir).fold(err => fail(err.formatted), identity)
    def request(args: ujson.Obj) = tools.execute(ToolCallRequest("search_code", args))
    val all = request(ujson.Obj("query" -> "SourceAnchor")).fold(err => fail(err.toString), identity)
    assert(all("backend").str == "keyword")
    assert(all("hits").arr.size == 2)
    val scoped =
      request(ujson.Obj("query" -> "SourceAnchor", "path" -> "src")).fold(err => fail(err.toString), identity)
    assert(scoped("hits").arr.map(_("path").str).toVector == Vector("src/Anchor.scala"))
    assert(request(ujson.Obj("query" -> "SourceAnchor", "path" -> "..")).isLeft)
    assert(request(ujson.Obj("path" -> "src")).isLeft)
  }

  test("workspace mode refuses to write outside the workspace, including missing parent directories") {
    val outer = Files.createTempDirectory("psi-tools-")
    val dir   = Files.createDirectory(outer.resolve("project"))
    val write = ToolCallRequest("write", ujson.Obj("path" -> "../other/nested.txt", "content" -> "test"))
    assert(CodingTools.create(dir, ToolMode.Workspace).toOption.get.execute(write).isLeft)
    assert(Files.notExists(outer.resolve("other")))
  }

  test("workspace mode refuses linked paths into other directories") {
    val dir     = Files.createTempDirectory("psi-tools-")
    val outside = Files.createTempDirectory("psi-tools-outside-")
    Files.writeString(outside.resolve("existing.txt"), "outside")
    val link = dir.resolve("linked")
    if sys.props("os.name").startsWith("Windows") then
      val junction = CodingTools.runCommand(dir, s"""mklink /J linked "$outside"""").fold(fail(_), identity)
      assert(junction.exitCode == 0, junction.stdout + junction.stderr)
    else Files.createSymbolicLink(link, outside)
    val registry = CodingTools.create(dir, ToolMode.Workspace).toOption.get
    try
      assert(registry.execute(ToolCallRequest("read", ujson.Obj("path" -> "linked/existing.txt"))).isLeft)
      val search = registry
        .execute(ToolCallRequest("search_code", ujson.Obj("query" -> "outside")))
        .fold(err => fail(err.toString), identity)
      assert(search("hits").arr.isEmpty)
      assert(
        registry.execute(ToolCallRequest("search_code", ujson.Obj("query" -> "outside", "path" -> "linked"))).isLeft
      )
      val write = ToolCallRequest("write", ujson.Obj("path" -> "linked/new.txt", "content" -> "test"))
      assert(registry.execute(write).isLeft)
      assert(Files.notExists(outside.resolve("new.txt")))
    finally Files.deleteIfExists(link)
  }

  test("large reads return a limited preview and oversized files cannot be edited") {
    val dir  = Files.createTempDirectory("psi-tools-")
    val file = dir.resolve("large.txt")
    Files.writeString(file, "x" * (2 * 1024 * 1024 + 1))
    val registry = CodingTools.create(dir).toOption.get
    val result = registry
      .execute(ToolCallRequest("read", ujson.Obj("path" -> "large.txt")))
      .fold(err => fail(err.toString), identity)
    assert(result("content").str.length == 512 * 1024)
    assert(result("truncated").bool)
    assert(CodingTools.editFile(file, "x", "y").left.toOption.exists(_.contains("too large")))
  }

  test("shell drains both streams and truncates independently of the command exit code") {
    val dir = Files.createTempDirectory("psi-tools-")
    val command =
      if sys.props("os.name").startsWith("Windows") then "for /L %i in (1,1,2000) do @(echo stdout & echo stderr 1>&2)"
      else "for ((i=0; i<2000; i++)); do printf 'stdout\\n'; printf 'stderr\\n' >&2; done"
    val result = CodingTools.runCommand(dir, command, maxOutputBytes = 128).fold(fail(_), identity)
    assert(result.exitCode == 0)
    assert(!result.timedOut)
    assert(result.stdout.startsWith("stdout"))
    assert(result.stderr.startsWith("stderr"))
    assert(result.stdout.endsWith("... (truncated)") && result.stderr.endsWith("... (truncated)"))
    assert(result.stdout.length < 160 && result.stderr.length < 160)
  }

  test("shell reports timeouts instead of waiting for a command to finish") {
    val dir     = Files.createTempDirectory("psi-tools-")
    val command = if sys.props("os.name").startsWith("Windows") then "ping -n 6 127.0.0.1" else "sleep 5"
    val result  = CodingTools.runCommand(dir, command, timeoutMs = 100).fold(fail(_), identity)
    assert(result.timedOut)
    assert(result.exitCode == -1)
  }
