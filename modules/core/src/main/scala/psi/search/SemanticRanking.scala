package psi.search

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.LinkedHashMap
import java.util.concurrent.TimeUnit
import scala.collection.mutable

private[search] trait Embedder:
  def model: String
  def queryInput(query: String): String = query
  def embed(inputs: Vector[String], timeoutMillis: Long): Either[String, Vector[Array[Double]]]

final private[search] case class EmbeddingLimits(
    maxMillis: Long = 15000,
    maxRequestMillis: Long = 8000,
    batchSize: Int = 16,
    cacheEntries: Int = 2048
)

final private[search] case class SemanticResult(indices: Vector[Int], partial: Boolean, warning: Option[String])

final private[search] class SemanticRanking(embedder: Embedder, limits: EmbeddingLimits):
  private val MaxDimensions = 4096
  // The search service serializes calls. Bound even when the workspace and query scope change.
  private val cache = new LinkedHashMap[String, Array[Float]](16, 0.75f, true)

  def rank(query: String, chunks: Vector[Chunk]): SemanticResult =
    val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(limits.maxMillis)

    def request(inputs: Vector[String], dimension: Option[Int]): Either[String, Vector[Array[Float]]] =
      val remaining = TimeUnit.NANOSECONDS.toMillis(deadline - System.nanoTime())
      if remaining <= 0 then Left("embedding time budget reached")
      else
        embedder.embed(inputs, math.min(remaining, limits.maxRequestMillis)).flatMap { vectors =>
          if vectors.size != inputs.size then Left("wrong number of embedding vectors")
          else
            val normalized = vectors.map(normalize)
            if normalized.forall(_.exists(v => dimension.forall(_ == v.length))) then Right(normalized.flatten)
            else Left("invalid embedding dimensions or values")
        }

    def fallback(reason: String): SemanticResult =
      SemanticResult(
        Vector.empty,
        partial = true,
        Some(s"Ollama unavailable for semantic ranking ($reason); using keyword search.")
      )

    request(Vector(embedder.queryInput(query)), None) match
      case Left(reason) => fallback(reason)
      case Right(queryVectors) =>
        val queryVector = queryVectors.head
        val digest      = MessageDigest.getInstance("SHA-256")
        val keys = chunks.map { chunk =>
          digest.update(embedder.model.getBytes(UTF_8))
          digest.update(0.toByte)
          digest.update(chunk.path.getBytes(UTF_8))
          digest.update(0.toByte)
          java.util.Base64.getEncoder.encodeToString(digest.digest(chunk.text.getBytes(UTF_8)))
        }
        val scores  = mutable.Map.empty[Int, Double]
        val missing = Vector.newBuilder[Int]
        keys.indices.foreach { i =>
          Option(cache.get(keys(i))).filter(_.length == queryVector.length) match
            case Some(vector) => scores(i) = dot(queryVector, vector)
            case None         => missing += i
        }
        val batches = missing.result().grouped(limits.batchSize)
        var failure = Option.empty[String]
        while batches.hasNext && failure.isEmpty do
          val batch = batches.next()
          val inputs = batch.map { i =>
            val chunk = chunks(i)
            s"${chunk.path}\n${chunk.text}"
          }
          request(inputs, Some(queryVector.length)) match
            case Left(reason) => failure = Some(reason)
            case Right(vectors) =>
              batch.zip(vectors).foreach { (i, vector) =>
                cache.put(keys(i), vector)
                if cache.size() > limits.cacheEntries then
                  val oldest = cache.keySet().iterator()
                  oldest.next()
                  oldest.remove()
                scores(i) = dot(queryVector, vector)
              }
        if scores.isEmpty then fallback(failure.getOrElse("no source embeddings"))
        else
          val ordered = scores.keysIterator.toVector.sortBy(i => (-scores(i), i))
          SemanticResult(
            ordered,
            partial = failure.nonEmpty,
            failure.map(reason =>
              s"Semantic index covers ${scores.size}/${chunks.size} chunks ($reason); keyword search covered all scanned chunks."
            )
          )

  private def normalize(vector: Array[Double]): Option[Array[Float]] =
    if vector.isEmpty || vector.length > MaxDimensions || vector.exists(v => !java.lang.Double.isFinite(v)) then None
    else
      val norm = math.sqrt(vector.iterator.map(v => v * v).sum)
      Option.when(norm > 0 && java.lang.Double.isFinite(norm))(vector.map(v => (v / norm).toFloat))

  private def dot(a: Array[Float], b: Array[Float]): Double =
    var total = 0.0
    var i     = 0
    while i < a.length do
      total += a(i).toDouble * b(i)
      i += 1
    total
