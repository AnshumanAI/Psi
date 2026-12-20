package psi.session

import org.llm4s.llmconnect.model.UserMessage
import org.scalatest.funsuite.AnyFunSuite

class SessionTreeSpec extends AnyFunSuite:

  private def msg(id: String, parent: Option[String], text: String): MessageEntry =
    MessageEntry(id, parent, "2026-01-01T00:00:00Z", UserMessage(text))

  private val tree: Vector[SessionEntry] = Vector(
    msg("u1", None, "hello"),
    msg("a1", Some("u1"), "hi"),
    msg("u2", Some("a1"), "approach A"),
    msg("a2", Some("u2"), "doing A"),
    msg("u3", Some("a1"), "approach B"),
    msg("a3", Some("u3"), "doing B")
  )

  test("pathTo follows parentId to the root") {
    val path = SessionTree.pathTo(tree, Some("a2")).map(_.id)
    assert(path == Vector("u1", "a1", "u2", "a2"))
  }

  test("sibling branches do not leak into the active path") {
    val msgs = SessionTree.conversation(tree, Some("a3")).messages.map(_.content)
    assert(msgs == Seq("hello", "hi", "approach B", "doing B"))
  }

  test("common ancestor is the deepest shared node") {
    assert(SessionTree.commonAncestor(tree, "a2", "a3").contains("a1"))
  }

  test("render marks the active leaf") {
    val text = SessionTree.render(tree, Some("a2"))
    assert(text.contains("a2"))
    assert(text.contains("←"))
    assert(text.contains("approach A"))
  }

  test("compaction replaces the discarded span with a summary") {
    val entries = tree.take(4) :+ CompactionEntry(
      id = "cmp1",
      parentId = Some("a2"),
      timestamp = "2026-01-01T00:00:00Z",
      summary = "did A",
      tokensBefore = 12,
      firstKeptEntryId = Some("u2")
    )
    val msgs = SessionTree.conversation(entries, Some("cmp1")).messages.map(_.content)
    assert(msgs.head.contains("did A"))
    assert(msgs.tail == Seq("approach A", "doing A"))
    val later     = entries :+ msg("after", Some("cmp1"), "later turn")
    val recovered = SessionTree.conversation(later, Some("after")).messages.map(_.content)
    assert(recovered == msgs :+ "later turn")
  }
