package psi.tui

import org.llm4s.agent.streaming.AgentEvent
import org.llm4s.llmconnect.model.{AssistantMessage, SystemMessage, UserMessage}
import org.scalatest.funsuite.AnyFunSuite
import psi.runtime.{AgentSession, SessionState}
import psi.session.{LoadedSession, MessageEntry, SessionHeader}
import psi.tui.PsiTuiModel.Model
import termflow.tui.{InMemoryHistoryStore, PromptHistory}

import java.nio.file.Path
import java.time.Instant

class PsiTuiSpec extends AnyFunSuite:
  private val cwd = Path.of(".").toAbsolutePath.normalize()
  private val now = Instant.now()

  private def running(pump: EventPump): Model =
    val session = new AgentSession(null, null, cwd, null, "test", persist = false, SessionState(false, cwd, None, None))
    Model(
      80,
      24,
      session,
      Vector.empty,
      0,
      true,
      PromptHistory.initial(InMemoryHistoryStore(maxEntries = 10)),
      Pending.Running(1),
      "running",
      1,
      pump
    )

  test("the final UI update renders all queued deltas, even before the first tick") {
    val pump  = new EventPump
    val model = running(pump)
    for _ <- 1 to 80 do pump.offer(AgentEvent.TextDelta("x", now))
    assert(PsiTuiUpdate.finish(model, 0, None) == model)
    val finished = PsiTuiUpdate.finish(model, 1, None)
    assert(finished.pending == Pending.Idle)
    assert(finished.entries == Vector(Entry(Role.Assistant, "x" * 80)))
    assert(!pump.offer(AgentEvent.TextDelta("late", now)))
  }

  test("a busy pump only signals once until its queue is drained") {
    val pump  = new EventPump
    val event = AgentEvent.TextDelta("x", now)
    assert(pump.offer(event))
    assert(!pump.offer(event))
    assert(pump.drain(1) == (Vector(event), true))
    assert(!pump.offer(event))
    assert(pump.drain() == (Vector(event, event), false))
    assert(pump.offer(event))
  }

  test("restored transcript contains user and assistant turns from the selected branch only") {
    val log = Vector(
      MessageEntry("sys", None, now.toString, SystemMessage("internal")),
      MessageEntry("user", Some("sys"), now.toString, UserMessage("hello")),
      MessageEntry("a", Some("user"), now.toString, AssistantMessage(Some("branch A"), Seq.empty)),
      MessageEntry("b", Some("user"), now.toString, AssistantMessage(Some("branch B"), Seq.empty))
    )
    val saved = LoadedSession(cwd.resolve("session.jsonl"), SessionHeader.create(cwd.toString, None), log, Some("b"))
    assert(Entry.saved(saved) == Vector(Entry(Role.User, "hello"), Entry(Role.Assistant, "branch B")))
  }

  test("multiline responses are rendered as separate transcript rows") {
    val model = running(new EventPump).copy(entries = Vector(Entry(Role.Assistant, "line one\r\nline two")))
    assert(PsiTuiView.transcriptLines(model) == Vector("psi: line one", "line two"))
  }
