package psi.graph

import org.scalatest.funsuite.AnyFunSuite
import psi.PsiError
import psi.runtime.{ SessionState, QueueMode }

import java.nio.file.Path
import java.util.concurrent.atomic.AtomicBoolean

class TurnGraphSpec extends AnyFunSuite:

  private def session(
    steer: Vector[String] = Vector.empty,
    follow: Vector[String] = Vector.empty,
    mode: QueueMode = QueueMode.OneAtATime
  ): SessionState =
    SessionState(
      persist = false,
      cwd = Path.of("."),
      loaded = None,
      agent = None,
      steering = steer,
      followUp = follow,
      steeringMode = mode,
      followUpMode = mode
    )

  private def recordingAct(seen: scala.collection.mutable.ArrayBuffer[String]): Graph.Node[TurnGraph.TurnState] =
    Graph.node { t =>
      seen += t.input
      Right(t)
    }

  test("steer is delivered after act") {
    val seen = scala.collection.mutable.ArrayBuffer.empty[String]
    val g    = TurnGraph.compile(TurnGraph.noopCompact, recordingAct(seen))
    val start = TurnGraph.TurnState(session(steer = Vector("course-correct")), "hello")
    assert(g.run(start).isRight)
    assert(seen.toVector == Vector("hello", "course-correct"))
  }

  test("follow-up is delivered after act when steer is empty") {
    val seen = scala.collection.mutable.ArrayBuffer.empty[String]
    val g    = TurnGraph.compile(TurnGraph.noopCompact, recordingAct(seen))
    val start = TurnGraph.TurnState(session(follow = Vector("then summarize")), "hello")
    assert(g.run(start).isRight)
    assert(seen.toVector == Vector("hello", "then summarize"))
  }

  test("abort before expand is Cancelled") {
    val seen      = scala.collection.mutable.ArrayBuffer.empty[String]
    val cancelled = new AtomicBoolean(true)
    val g         = TurnGraph.compile(TurnGraph.noopCompact, recordingAct(seen))
    val start     = TurnGraph.TurnState(session(), "hello", () => cancelled.get())
    g.run(start) match
      case Left(_: PsiError.Cancelled) => assert(seen.isEmpty)
      case other                       => fail(s"unexpected $other")
  }

  test("beforePrompt and beforeCompact hooks run in order") {
    val seen = scala.collection.mutable.ArrayBuffer.empty[String]
    def mark(label: String): Graph.Node[TurnGraph.TurnState] =
      Graph.pure { t =>
        seen += label
        t
      }
    val hooks =
      TurnGraph.ExtensionHooks(beforeCompact = Vector(mark("compact-a")))
        .andThen(TurnGraph.ExtensionHooks(beforeCompact = Vector(mark("compact-b")), beforePrompt = Vector(mark("prompt"))))
    val g = TurnGraph.compile(TurnGraph.noopCompact, recordingAct(seen), hooks = hooks)
    assert(g.run(TurnGraph.TurnState(session(), "hello")).isRight)
    assert(seen.toVector == Vector("compact-a", "compact-b", "prompt", "hello"))
  }

  test("empty prompt is a protocol error") {
    val g = TurnGraph.compile(TurnGraph.noopCompact, TurnGraph.noopCompact)
    g.run(TurnGraph.TurnState(session(), "  ")) match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("empty"))
      case other                        => fail(s"unexpected $other")
  }
