package psi.runtime

import org.llm4s.llmconnect.model.UserMessage
import org.scalatest.funsuite.AnyFunSuite
import psi.session.{ MessageEntry, SessionEntry }

class CompactionSpec extends AnyFunSuite:

  private def msg(id: String, parent: Option[String], text: String): MessageEntry =
    MessageEntry(id, parent, "2026-01-01T00:00:00Z", UserMessage(text))

  private val path: Vector[SessionEntry] = Vector(
    msg("u1", None, "one"),
    msg("u2", Some("u1"), "two"),
    msg("u3", Some("u2"), "three"),
    msg("u4", Some("u3"), "four"),
    msg("u5", Some("u4"), "five")
  )

  test("cut keeps a tail and names firstKeptEntryId") {
    val cut = Compaction.cut(path, keepMessages = 2).getOrElse(fail("cut failed"))
    assert(cut.firstKeptEntryId == "u4")
    assert(cut.discarded.map(_.id) == Vector("u1", "u2", "u3"))
  }

  test("cut fails closed on a short path") {
    assert(Compaction.cut(path.take(1)).isLeft)
  }

  test("fallback summary includes user text and optional focus") {
    val text = Compaction.fallbackSummary(path.take(2), Some("keep the API"))
    assert(text.contains("one"))
    assert(text.contains("keep the API"))
    assert(text.contains("## Goal"))
  }
