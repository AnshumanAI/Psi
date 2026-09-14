package psi.runtime

import org.scalatest.funsuite.AnyFunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class SettingsSpec extends AnyFunSuite:

  test("missing settings file is defaults") {
    val dir = Files.createTempDirectory("psi-set-")
    assert(Settings.read(dir.resolve("nope.json")) == Settings())
  }

  test("reads thinking and queue modes from JSON") {
    val dir  = Files.createTempDirectory("psi-set-")
    val file = dir.resolve("settings.json")
    Files.writeString(
      file,
      """{"defaultThinkingLevel":"high","steeringMode":"all","followUpMode":"one-at-a-time"}""",
      StandardCharsets.UTF_8
    )
    val s = Settings.read(file)
    assert(s.thinking == ThinkingLevel.High)
    assert(s.steeringMode == QueueMode.All)
    assert(s.followUpMode == QueueMode.OneAtATime)
  }

  test("ThinkingLevel cycles") {
    assert(ThinkingLevel.Off.next == ThinkingLevel.Minimal)
    assert(ThinkingLevel.fromString("xhigh").contains(ThinkingLevel.XHigh))
  }
