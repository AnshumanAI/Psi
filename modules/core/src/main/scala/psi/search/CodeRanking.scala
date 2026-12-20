package psi.search

import java.util.Locale
import scala.collection.mutable

final private[search] case class Chunk(path: String, startLine: Int, endLine: Int, text: String)

private[search] object CodeRanking:
  private val ChunkLines         = 32
  private val ChunkChars         = 1800
  private val Overlap            = 6
  private val Word               = """[\p{L}\p{N}_$]+""".r
  private val IdentifierBoundary = """[_$]+|(?<=[\p{Ll}\p{Nd}])(?=\p{Lu})|(?<=\p{Lu})(?=\p{Lu}\p{Ll})""".r
  private val StopWords = Set(
    "a",
    "an",
    "and",
    "are",
    "at",
    "by",
    "can",
    "do",
    "does",
    "for",
    "from",
    "how",
    "i",
    "in",
    "is",
    "it",
    "of",
    "on",
    "or",
    "that",
    "the",
    "this",
    "to",
    "what",
    "when",
    "where",
    "which",
    "with"
  )

  def chunk(sources: Sources, maxChunks: Int): (Vector[Chunk], Boolean) =
    val out     = Vector.newBuilder[Chunk]
    val files   = sources.files.iterator
    var count   = 0
    var partial = sources.partial
    while files.hasNext && count < maxChunks do
      val file  = files.next()
      val lines = file.text.linesIterator.toVector
      var start = 0
      while start < lines.size && count < maxChunks do
        val text = new StringBuilder
        var end  = start
        var full = false
        while end < lines.size && end - start < ChunkLines && !full do
          val line = lines(end)
          if end == start && line.length > ChunkChars then
            text.append(line.take(ChunkChars))
            end += 1
            partial = true
          else if text.length + line.length + (if end > start then 1 else 0) > ChunkChars then full = true
          else
            if end > start then text.append('\n')
            text.append(line)
            end += 1
        val snippet = text.result()
        if !snippet.isBlank then
          out += Chunk(file.path, start + 1, end, snippet)
          count += 1
        start = if end >= lines.size then end else end - math.min(Overlap, (end - start) / 2)
      if start < lines.size then partial = true
    (out.result(), partial || files.hasNext)

  private def lower(text: String): String = text.toLowerCase(Locale.ROOT)

  private def tokens(text: String): Iterator[String] = Word.findAllIn(text).flatMap { word =>
    val full = lower(word)
    // Keep the exact identifier as well as its parts (SessionStore, session, store).
    Iterator.single(full) ++ IdentifierBoundary.split(word).iterator.map(lower).filter(t => t.nonEmpty && t != full)
  }

  private def queryTerms(query: String): Vector[String] =
    val all    = tokens(query).take(64).toVector.distinct
    val useful = all.filterNot(StopWords)
    if useful.nonEmpty then useful else all

  def previewAnchor(query: String, lines: Vector[String]): Int =
    val phrase = lower(query)
    val exact  = lines.indexWhere(line => lower(line).contains(phrase))
    if exact >= 0 then exact
    else
      val terms = queryTerms(query).toSet
      lines.indices.maxBy(i => (tokens(lines(i)).filter(terms).toSet.size, -i))

  def keyword(query: String, chunks: Vector[Chunk]): Vector[Int] =
    if chunks.isEmpty then Vector.empty
    else
      val terms       = queryTerms(query)
      val termSet     = terms.toSet
      val needle      = lower(query)
      val exactSymbol = Word.pattern.matcher(query).matches()
      val stats = chunks.map { chunk =>
        val freq   = mutable.Map.empty[String, Int]
        var length = 0
        tokens(chunk.text).foreach { token =>
          length += 1
          if termSet(token) then freq.updateWith(token)(n => Some(n.getOrElse(0) + 1))
        }
        (length, freq)
      }
      val n         = chunks.size.toDouble
      val lengthAvg = math.max(1.0, stats.iterator.map(_._1.toLong).sum / n)
      val idf = terms.map { term =>
        val df = stats.count(_._2.contains(term))
        (term, math.log1p((n - df + 0.5) / (df + 0.5)))
      }
      val sorted = chunks.indices.iterator
        .map { i =>
          val chunk          = chunks(i)
          val (length, freq) = stats(i)
          val norm           = 1.2 * (0.25 + 0.75 * length / lengthAvg)
          val bm25 = idf.iterator.map { (term, weight) =>
            val tf = freq.getOrElse(term, 0)
            weight * (2.2 * tf) / (tf + norm)
          }.sum
          val pathMatches = tokens(chunk.path).filter(termSet).toSet.size * 1.4
          val basename    = lower(chunk.path.split('/').last)
          val stem        = basename.takeWhile(_ != '.')
          val exact =
            if exactSymbol then (if stem == needle then 7.0 else 0.0) + (if freq.contains(needle) then 2.5 else 0.0)
            else if needle.length >= 3 && lower(chunk.text).contains(needle) then 5.0
            else 0.0
          (i, bm25 + pathMatches + exact)
        }
        .filter(_._2 > 0)
        .toVector
      sorted
        .sortBy { (i, score) =>
          val chunk = chunks(i)
          (-score, chunk.path, chunk.startLine)
        }
        .map(_._1)

  /** Fuse by rank, not by incompatible BM25 and cosine score scales. */
  def fuse(keyword: Vector[Int], semantic: Vector[Int]): Vector[Int] =
    val scores = mutable.Map.empty[Int, Double]
    def add(ranked: Vector[Int], weight: Double): Unit =
      ranked.zipWithIndex.foreach { (id, rank) =>
        scores(id) = scores.getOrElse(id, 0.0) + weight / (21.0 + rank)
      }
    add(keyword, 1.15)
    add(semantic, 1.0)
    scores.keysIterator.toVector.sortBy(id => (-scores(id), id))
