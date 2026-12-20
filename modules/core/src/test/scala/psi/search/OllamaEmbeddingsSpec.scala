package psi.search

import com.sun.net.httpserver.{HttpExchange, HttpServer}
import org.scalatest.funsuite.AnyFunSuite

import java.net.{InetSocketAddress, URI}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import scala.util.Using

class OllamaEmbeddingsSpec extends AnyFunSuite:
  private def loopback(handler: HttpExchange => Unit)(test: (OllamaEmbeddings, HttpServer) => Unit): Unit =
    val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    server.createContext(
      "/api/embed",
      exchange =>
        try handler(exchange)
        finally exchange.close()
    )
    server.start()
    val uri = URI.create(s"http://127.0.0.1:${server.getAddress.getPort}/api/embed")
    try test(new OllamaEmbeddings(uri), server)
    finally server.stop(0)

  private def respond(exchange: HttpExchange, status: Int, data: Array[Byte]): Unit =
    exchange.getRequestBody.readAllBytes()
    exchange.sendResponseHeaders(status, data.length.toLong)
    Using.resource(exchange.getResponseBody)(_.write(data))

  test("local Ollama receives a bounded batch with the selected embedding model") {
    val seen = new AtomicReference[ujson.Value]()
    loopback { exchange =>
      seen.set(ujson.read(exchange.getRequestBody.readAllBytes()))
      respond(exchange, 200, """{"embeddings":[[0.1,0.9],[0.9,0.1]]}""".getBytes(UTF_8))
    } { (client, _) =>
      val inputs = Vector("first", "second")
      val rows   = client.embed(inputs, 5000).fold(fail(_), identity)
      assert(rows.map(_.toVector) == Vector(Vector(0.1, 0.9), Vector(0.9, 0.1)))
      assert(seen.get()("model").str == "qwen3-embedding:0.6b")
      assert(seen.get()("input").arr.map(_.str).toVector == inputs)
      assert(!seen.get()("truncate").bool)
    }
  }

  test("malformed batches and missing models are recoverable errors") {
    loopback(respond(_, 200, """{"embeddings":[["not a number"]]}""".getBytes(UTF_8))) { (client, _) =>
      assert(client.embed(Vector("query"), 5000).swap.toOption.exists(_.contains("malformed")))
    }
    loopback(respond(_, 404, "{}".getBytes(UTF_8))) { (client, _) =>
      assert(client.embed(Vector("query"), 5000).swap.toOption.exists(_.contains("model not installed")))
    }
  }

  test("the embedding transport rejects redirects and non-loopback endpoints") {
    val followed = new AtomicBoolean(false)
    loopback { exchange =>
      exchange.getResponseHeaders.add("Location", "/redirect-target")
      respond(exchange, 307, "{}".getBytes(UTF_8))
    } { (client, server) =>
      server.createContext(
        "/redirect-target",
        exchange =>
          followed.set(true)
          exchange.close()
      )
      val result = client.embed(Vector("query"), 5000)
      assert(result == Left("embedding endpoint returned HTTP 307"))
      assert(!followed.get())
    }
    intercept[IllegalArgumentException] {
      new OllamaEmbeddings(URI.create("https://example.com/api/embed"))
    }
  }

  test("an oversized response is rejected before decoding") {
    loopback(respond(_, 200, Array.fill[Byte](3 * 1024 * 1024)(32))) { (client, _) =>
      assert(client.embed(Vector("query"), 5000).isLeft)
    }
  }

  test("a stalled body is subject to the same deadline as the headers") {
    val release = new CountDownLatch(1)
    loopback { exchange =>
      exchange.sendResponseHeaders(200, 100L)
      release.await(3, TimeUnit.SECONDS)
      ()
    } { (client, _) =>
      try assert(client.embed(Vector("query"), 600).swap.toOption.exists(_.contains("timed out")))
      finally release.countDown()
    }
  }
