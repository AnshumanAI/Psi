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
    val req = ToolCallRequest("read", ujson.Obj("path" -> outside.toString))
    val res = registry.execute(req)
    assert(res.isLeft)
  }
