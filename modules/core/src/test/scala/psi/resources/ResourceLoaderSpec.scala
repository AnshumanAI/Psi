package psi.resources

import org.scalatest.funsuite.AnyFunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class ResourceLoaderSpec extends AnyFunSuite:

  test("loads AGENTS.md from cwd") {
    val dir = Files.createTempDirectory("psi-ctx-")
    Files.writeString(dir.resolve("AGENTS.md"), "be terse", StandardCharsets.UTF_8)
    val files = ResourceLoader.loadContextFiles(dir)
    assert(files.exists(_._2.contains("be terse")))
  }

  test("AGENTS.override.md replaces other context files in that directory") {
    val dir = Files.createTempDirectory("psi-ctx-")
    Files.writeString(dir.resolve("AGENTS.md"), "old", StandardCharsets.UTF_8)
    Files.writeString(dir.resolve("AGENTS.override.md"), "override", StandardCharsets.UTF_8)
    val fromDir = ResourceLoader.loadFromDir(dir)
    assert(fromDir.map(_._2) == Seq("override"))
  }

  test("searchDirs includes cwd") {
    val dir = Files.createTempDirectory("psi-ctx-")
    assert(ResourceLoader.searchDirs(dir).contains(dir.toAbsolutePath.normalize()))
  }

  test("project memory is optional and is included alongside project rules") {
    val dir = Files.createTempDirectory("psi-ctx-")
    assert(ProjectMemory.read(dir) == Right(None))
    Files.createDirectory(dir.resolve(".psi"))
    Files.writeString(dir.resolve("AGENTS.md"), "Run tests before release")
    Files.writeString(dir.resolve(ProjectMemory.RelativePath), "Decided to keep JSONL sessions")
    val addition = ResourceLoader.systemAddition(dir).get
    assert(addition.contains("Run tests before release"))
    assert(addition.contains("Project memory (.psi/memory.md):\n\nDecided to keep JSONL sessions"))
  }

  test("project memory is bounded and does not bleed into a different workspace") {
    val dir   = Files.createTempDirectory("psi-ctx-")
    val other = Files.createDirectory(dir.resolve("another-workspace"))
    Files.createDirectory(dir.resolve(".psi"))
    Files.writeString(dir.resolve(ProjectMemory.RelativePath), ("x" * ProjectMemory.MaxBytes) + "not loaded")
    val notes = ProjectMemory.read(dir).toOption.flatten.get
    assert(notes.endsWith("[Project memory truncated at 16 KiB.]"))
    assert(!notes.contains("not loaded"))
    assert(ProjectMemory.read(other) == Right(None))
  }
