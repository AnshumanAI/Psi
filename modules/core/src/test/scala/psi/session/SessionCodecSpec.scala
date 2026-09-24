package psi.session

import org.llm4s.llmconnect.model.UserMessage
import org.scalatest.funsuite.AnyFunSuite

import java.nio.file.Files

class SessionCodecSpec extends AnyFunSuite:

  test("header round-trips") {
    val header = SessionHeader.create("/tmp/project", Some("demo"))
    val line   = SessionCodec.writeHeader(header)
    val read   = SessionCodec.readHeader(line).getOrElse(fail(line))
    assert(read.id == header.id)
    assert(read.cwd == header.cwd)
    assert(read.name.contains("demo"))
    assert(read.version == 3)
  }

  test("message entry round-trips") {
    val entry = MessageEntry(
      id = "abcd1234",
      parentId = None,
      timestamp = "2026-01-01T00:00:00Z",
      message = UserMessage("hello")
    )
    val line = SessionCodec.writeEntry(entry)
    val read = SessionCodec.readEntry(line).getOrElse(fail(line))
    read match
      case MessageEntry(id, parentId, _, msg) =>
        assert(id == "abcd1234")
        assert(parentId.isEmpty)
        assert(msg.content == "hello")
      case other => fail(s"unexpected $other")
  }

  test("compaction and branch_summary round-trip") {
    val cmp = CompactionEntry("c1", Some("abcd1234"), "2026-01-01T00:00:00Z", "sum", 9, Some("abcd1234"))
    val br  = BranchSummaryEntry("b1", Some("c1"), "2026-01-01T00:00:01Z", "left path", Some("c1"))
    SessionCodec.readEntry(SessionCodec.writeEntry(cmp)) match
      case Right(CompactionEntry(id, _, _, summary, tokens, kept)) =>
        assert(id == "c1")
        assert(summary == "sum")
        assert(tokens == 9)
        assert(kept.contains("abcd1234"))
      case other => fail(s"unexpected $other")
    SessionCodec.readEntry(SessionCodec.writeEntry(br)) match
      case Right(BranchSummaryEntry(id, _, _, summary, from)) =>
        assert(id == "b1")
        assert(summary == "left path")
        assert(from.contains("c1"))
      case other => fail(s"unexpected $other")
  }

  test("model_change round-trips") {
    val entry = ModelChangeEntry("m1", Some("abcd1234"), "2026-01-01T00:00:00Z", "anthropic-main", "claude-sonnet-4-5")
    SessionCodec.readEntry(SessionCodec.writeEntry(entry)) match
      case Right(ModelChangeEntry(id, parentId, _, provider, modelId)) =>
        assert(id == "m1")
        assert(parentId.contains("abcd1234"))
        assert(provider == "anthropic-main")
        assert(modelId == "claude-sonnet-4-5")
      case other => fail(s"unexpected $other")
  }

  test("session store create load append") {
    val cwd = Files.createTempDirectory("psi-session-")
    val created = SessionStore.create(cwd, Some("t")).fold(err => fail(err.formatted), identity)
    val withMsg = SessionStore.appendMessage(created, UserMessage("hi")).fold(err => fail(err.formatted), identity)
    val loaded  = SessionStore.load(withMsg.path).fold(err => fail(err.formatted), identity)
    assert(loaded.header.name.contains("t"))
    assert(loaded.conversation.messages.map(_.content) == Seq("hi"))
  }
