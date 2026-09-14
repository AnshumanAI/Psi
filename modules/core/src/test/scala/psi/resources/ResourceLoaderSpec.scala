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
