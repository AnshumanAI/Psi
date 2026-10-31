package psi.runtime

import org.scalatest.funsuite.AnyFunSuite
import org.llm4s.llmconnect.LLMClient

import java.nio.file.Path

class AgentSessionSpec extends AnyFunSuite:

  test("steer records each call as an action") {
    val session = new AgentSession(
      null.asInstanceOf[LLMClient],
      null,
      Path.of("."),
      null,
      "test",
      persist = false,
      initial = SessionState(persist = false, cwd = Path.of("."), loaded = None, agent = None)
    )

    assert(session.steer(" same ").isRight)
    assert(session.steer("same").isRight)
    assert(session.clearQueue() == (Vector("same", "same"), Vector.empty))
  }
