package psi.rpc

import org.scalatest.funsuite.AnyFunSuite
import psi.PsiError
import psi.runtime.{RpcSession, SessionSnapshot, ThinkingLevel}

import java.io.{BufferedReader, ByteArrayOutputStream, PrintStream, StringReader}
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean

class RpcModeSpec extends AnyFunSuite:

  test("unknown command is a protocol error") {
    val dummy = null.asInstanceOf[psi.runtime.AgentSession]
    RpcMode.handle(dummy, """{"type":"nope"}""") match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("unknown command"))
      case other                        => fail(s"unexpected $other")
  }

  test("invalid requests return correlated errors and do not stop subsequent JSONL requests") {
    val input = new BufferedReader(
      new StringReader(
        """[]
        |{"id":"missing-type","type":5}
        |{"id":"wrong-command","type":"unknown"}
        |{"id":"ok","type":"get_state"}
        |""".stripMargin
      )
    )
    val bytes  = new ByteArrayOutputStream()
    val output = new PrintStream(bytes, true, StandardCharsets.UTF_8)
    assert(RpcMode.run(new SlowPromptSession, input, output).isRight)

    val responses = bytes.toString(StandardCharsets.UTF_8).linesIterator.map(s => ujson.read(s)).toVector
    assert(responses.size == 4)
    assert(!responses(0)("success").bool)
    assert(responses(0)("error").str.contains("JSON object"))
    assert(!responses(1)("success").bool && responses(1)("id").str == "missing-type")
    assert(responses(2)("id").str == "wrong-command" && responses(2)("command").str == "unknown")
    assert(responses(3)("success").bool && responses(3)("id").str == "ok")
    assert(responses(3)("data")("toolMode").str == "read-only")
  }
  test("invalid json is a protocol error") {
    val dummy = null.asInstanceOf[psi.runtime.AgentSession]
    RpcMode.handle(dummy, "not-json") match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("invalid json"))
      case other                        => fail(s"unexpected $other")
  }

  test("RPC reads abort while a prompt is running") {
    val session = new SlowPromptSession
    val input = new BufferedReader(
      new StringReader(
        """{"type":"prompt","id":"p1","message":"slow"}
          |{"type":"abort","id":"a1"}
          |""".stripMargin
      )
    )
    val bytes  = new ByteArrayOutputStream()
    val output = new PrintStream(bytes, true, StandardCharsets.UTF_8)

    assert(RpcMode.run(session, input, output).isRight)
    assert(session.abortReceivedBeforeTurnFinished.get())
    assert(bytes.toString(StandardCharsets.UTF_8).contains("\"id\":\"a1\""))
  }

  final private class SlowPromptSession extends RpcSession:
    private val aborted                 = new CountDownLatch(1)
    val abortReceivedBeforeTurnFinished = new AtomicBoolean(false)
    @volatile private var running       = false

    override def isRunning: Boolean = running

    override private[psi] def promptWithStarted(
        text: String,
        onEvent: org.llm4s.agent.streaming.AgentEvent => Unit,
        onStarted: () => Unit
    ): PsiError.Result[org.llm4s.agent.AgentState] =
      running = true
      try
        onStarted()
        abortReceivedBeforeTurnFinished.set(aborted.await(2, TimeUnit.SECONDS))
        Left(PsiError.Cancelled())
      finally running = false

    override def steer(text: String): PsiError.Result[Unit]     = Right(())
    override def followUp(text: String): PsiError.Result[Unit]  = Right(())
    override def clearQueue(): (Vector[String], Vector[String]) = (Vector.empty, Vector.empty)
    override def snapshot: SessionSnapshot                      = SessionSnapshot(None, None, "fake", Path.of("."))
    override def modelName: String                              = "fake-model"
    override def providerName: String                           = "fake"
    override def thinking: ThinkingLevel                        = ThinkingLevel.Off
    override def state: Option[org.llm4s.agent.AgentState]      = None
    override def compact(focus: Option[String]): PsiError.Result[org.llm4s.agent.AgentState] =
      Left(PsiError.Session("no conversation"))
    override def newSession(name: Option[String]): PsiError.Result[Unit] = Right(())
    override def abort(): Unit                                           = aborted.countDown()
    override def setThinking(level: ThinkingLevel): Unit                 = ()
    override def cycleThinking: ThinkingLevel                            = ThinkingLevel.Off
    override def setLeaf(id: String): PsiError.Result[Unit]              = Right(())
    override def setModel(providerName: String): PsiError.Result[Unit]   = Right(())
