package psi.graph

import org.scalatest.funsuite.AnyFunSuite
import psi.PsiError

class GraphSpec extends AnyFunSuite:

  test("linear kleisli graph") {
    val inc  = Graph.pure[Int](_ + 1)
    val dbl  = Graph.pure[Int](_ * 2)
    val g = Graph.compile("inc", "inc" -> inc, "dbl" -> dbl) {
      case ("inc", _) => Graph.Route.Next("dbl")
      case _          => Graph.Route.End
    }
    assert(g.run(3) == Right(8))
  }

  test("unknown node is a protocol error") {
    val g = Graph.compile[Int]("missing") { (_, _) => Graph.Route.End }
    g.run(0) match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("unknown graph node"))
      case other                        => fail(s"unexpected $other")
  }

  test("cycle stops at maxHops") {
    val loop = Graph.pure[Int](_ + 1)
    val g = Graph.compile("a", "a" -> loop)(
      route = (_, _) => Graph.Route.Next("a"),
      maxHops = 3
    )
    g.run(0) match
      case Left(PsiError.Protocol(msg)) => assert(msg.contains("exceeded"))
      case other                        => fail(s"unexpected $other")
  }
