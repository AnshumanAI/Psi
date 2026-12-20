package psi.search

import java.net.{ProxySelector, URI}
import java.net.http.{HttpClient, HttpRequest, HttpTimeoutException}
import java.net.http.HttpResponse.{BodySubscriber, BodySubscribers}
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration
import java.util.concurrent.{CompletionStage, ExecutionException, Flow, TimeUnit, TimeoutException}
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.control.NonFatal

private[search] object OllamaEmbeddings:
  val Model           = "qwen3-embedding:0.6b"
  def local: Embedder = new OllamaEmbeddings(URI.create("http://127.0.0.1:11434/api/embed"))

final private[search] class OllamaEmbeddings(endpoint: URI) extends Embedder:
  require(
    endpoint.getScheme == "http" && endpoint.getHost == "127.0.0.1" &&
      endpoint.getPath == "/api/embed" && endpoint.getUserInfo == null &&
      endpoint.getQuery == null && endpoint.getFragment == null,
    "Ollama embeddings require a loopback /api/embed endpoint"
  )

  override val model: String   = OllamaEmbeddings.Model
  private val MaxResponseBytes = 2 * 1024 * 1024

  private lazy val client = HttpClient
    .newBuilder()
    .version(HttpClient.Version.HTTP_1_1)
    .connectTimeout(Duration.ofSeconds(2))
    .followRedirects(HttpClient.Redirect.NEVER)
    .proxy(ProxySelector.of(null))
    .build()

  override def queryInput(query: String): String =
    s"Instruct: Given a code search query, retrieve relevant source code or documentation.\nQuery: $query"

  override def embed(inputs: Vector[String], timeoutMillis: Long): Either[String, Vector[Array[Double]]] =
    val body = ujson.Obj("model" -> model, "input" -> ujson.Arr.from(inputs), "truncate" -> false)
    val request = HttpRequest
      .newBuilder(endpoint)
      .timeout(Duration.ofMillis(timeoutMillis))
      .header("Content-Type", "application/json")
      .POST(HttpRequest.BodyPublishers.ofString(ujson.write(body), UTF_8))
      .build()
    try
      val pending = client.sendAsync(request, _ => new BoundedBody(MaxResponseBytes))
      val response =
        try pending.get(timeoutMillis, TimeUnit.MILLISECONDS)
        finally if !pending.isDone then pending.cancel(true)
      response.statusCode() match
        case 200    => decode(response.body(), inputs.size)
        case 404    => Left(s"model not installed; run ollama pull $model")
        case status => Left(s"embedding endpoint returned HTTP $status")
    catch
      case _: TimeoutException => Left("embedding request timed out")
      case e: ExecutionException if e.getCause.isInstanceOf[HttpTimeoutException] =>
        Left("embedding request timed out")
      case _: InterruptedException =>
        Thread.currentThread().interrupt()
        Left("embedding request interrupted")
      case NonFatal(_) => Left("could not read embeddings from local Ollama")

  private def decode(bytes: Array[Byte], expected: Int): Either[String, Vector[Array[Double]]] = Try {
    val response = ujson.read(bytes)
    val rows     = response("embeddings").arr
    require(rows.size == expected)
    rows.iterator.map { row =>
      val numbers = row.arr
      require(numbers.nonEmpty && numbers.size <= 4096)
      numbers.iterator.map(_.num).toArray
    }.toVector
  }.toEither.left.map(_ => "malformed embedding response")

  /** Cap buffered response bytes before JSON decoding. */
  final private class BoundedBody(limit: Int) extends BodySubscriber[Array[Byte]]:
    private val delegate                        = BodySubscribers.ofByteArray()
    private var subscription: Flow.Subscription = scala.compiletime.uninitialized
    private var remaining                       = limit.toLong

    override def getBody(): CompletionStage[Array[Byte]] = delegate.getBody()
    override def onSubscribe(s: Flow.Subscription): Unit =
      subscription = s
      delegate.onSubscribe(s)

    override def onNext(buffers: java.util.List[ByteBuffer]): Unit =
      remaining -= buffers.asScala.iterator.map(_.remaining().toLong).sum
      if remaining >= 0 then delegate.onNext(buffers)
      else
        subscription.cancel()
        delegate.onError(new java.io.IOException("embedding response exceeded its size limit"))

    override def onError(error: Throwable): Unit = delegate.onError(error)
    override def onComplete(): Unit              = delegate.onComplete()
