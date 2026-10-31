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

  test("unknown future entries are preserved when reading a newer session") {
    val raw = ujson.read(
      """{"type":"future_event","id":"f1","parentId":null,"timestamp":"2026-01-01T00:00:00Z","payload":{"value":7}}"""
    )
    val parsed = SessionCodec.readEntry(ujson.write(raw), version = 4).fold(fail(_), identity)
    parsed match
      case unknown: UnknownEntry =>
        assert(unknown.tpe == "future_event")
        assert(ujson.read(SessionCodec.writeEntry(unknown)) == raw)
      case other => fail(s"unexpected $other")
  }

  test("session loading keeps known entries around an unknown entry") {
    val cwd = Files.createTempDirectory("psi-future-session-")
    val path = cwd.resolve("future.jsonl")
    val header = SessionHeader.create(cwd.toString, None).copy(version = 4)
    val first = MessageEntry("u1", None, "2026-01-01T00:00:00Z", UserMessage("before"))
    val future =
      """{"type":"future_event","id":"f1","parentId":"u1","timestamp":"2026-01-01T00:00:01Z","payload":{"value":7}}"""
    val last = MessageEntry("u2", Some("f1"), "2026-01-01T00:00:02Z", UserMessage("after"))
    val lines = Vector(SessionCodec.writeHeader(header), SessionCodec.writeEntry(first), future, SessionCodec.writeEntry(last))
    Files.writeString(path, lines.mkString(System.lineSeparator()) + System.lineSeparator())

    val loaded = SessionStore.load(path).fold(err => fail(err.formatted), identity)
    assert(loaded.entries.map(_.id) == Vector("u1", "f1", "u2"))
    assert(loaded.conversation.messages.map(_.content) == Seq("before", "after"))
  }

  test("session store create load append") {
    val cwd = Files.createTempDirectory("psi-session-")
    val created = SessionStore.create(cwd, Some("t")).fold(err => fail(err.formatted), identity)
    val withMsg = SessionStore.appendMessage(created, UserMessage("hi")).fold(err => fail(err.formatted), identity)
    val loaded  = SessionStore.load(withMsg.path).fold(err => fail(err.formatted), identity)
    assert(loaded.header.name.contains("t"))
    assert(loaded.conversation.messages.map(_.content) == Seq("hi"))
  }

  test("fork is fully readable and records its parent session") {
    val cwd = Files.createTempDirectory("psi-fork-")
    val created = SessionStore.create(cwd, Some("source")).fold(err => fail(err.formatted), identity)
    val withMessage = SessionStore.appendMessage(created, UserMessage("hello")).fold(err => fail(err.formatted), identity)

    val forked = SessionStore.fork(withMessage, cwd, None, Some("fork")).fold(err => fail(err.formatted), identity)
    val loaded = SessionStore.load(forked.path).fold(err => fail(err.formatted), identity)

    assert(loaded.header.parentSession.contains(withMessage.path.toString))
    assert(loaded.conversation.messages.map(_.content) == Seq("hello"))
  }
