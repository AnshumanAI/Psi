package psi.rpc

import org.scalatest.funsuite.AnyFunSuite
import psi.PsiError

class RpcModeSpec extends AnyFunSuite:

  test("unknown command is a protocol error") {
    val dummy = null.asInstanceOf[psi.runtime.AgentSession]
    RpcMode.handle(dummy, """{"type":"nope"}""") match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("unknown command"))
      case other                        => fail(s"unexpected $other")
  }

  test("invalid json is a protocol error") {
    val dummy = null.asInstanceOf[psi.runtime.AgentSession]
    RpcMode.handle(dummy, "not-json") match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("invalid json"))
      case other                        => fail(s"unexpected $other")
  }
