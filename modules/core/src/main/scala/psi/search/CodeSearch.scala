package psi.search

import psi.tools.Workspace
import upickle.default.*

import java.nio.file.Path
import scala.collection.mutable

enum SearchBackend(val label: String):
  case Keyword extends SearchBackend("keyword")
  case Ollama  extends SearchBackend("ollama")

object SearchBackend:
  val names: String = values.map(_.label).mkString(", ")

  def parse(value: String): Either[String, SearchBackend] =
    values.find(_.label == value.trim).toRight(s"Unknown search backend '$value'. Choose $names.")

final case class SearchHit(path: String, startLine: Int, endLine: Int, snippet: String)
object SearchHit:
  given ReadWriter[SearchHit] = macroRW

final case class SearchResult(backend: String, hits: Vector[SearchHit], partial: Boolean, warning: Option[String]):
  def text: String =
    val out = Vector.newBuilder[String]
    out += s"Search: $backend${if partial then " (partial results)" else ""}"
    warning.foreach(out += _)
    if hits.isEmpty then out += "No matching source found."
    else
      hits.foreach { hit =>
        out += s"${SearchResult.safe(hit.path, multiline = false)}:${hit.startLine}-${hit.endLine}"
        SearchResult.safe(hit.snippet, multiline = true).linesIterator.foreach(line => out += s"  $line")
      }
    out.result().mkString("\n")

object SearchResult:
  given ReadWriter[SearchResult] = macroRW

  private def safe(text: String, multiline: Boolean): String =
    text.map(c =>
      if multiline && (c == '\n' || c == '\t') then c
      else if Character.isISOControl(c) || Character.getType(c) == Character.FORMAT then ' '
      else c
    )

final class CodeSearch private[search] (
    workspace: Workspace,
    embedder: Option[Embedder],
    scanLimits: ScanLimits = ScanLimits(),
    maxChunks: Int = 2048,
    embeddingLimits: EmbeddingLimits = EmbeddingLimits()
):
  private lazy val semantic = embedder.map(new SemanticRanking(_, embeddingLimits))

  def search(query: String, scope: Option[String] = None): Either[String, SearchResult] = synchronized {
    val trimmed = query.trim
    if trimmed.isBlank then Left("Search query must not be empty")
    else if query.length > 512 then Left("Search query is too long (maximum 512 characters)")
    else
      WorkspaceSources.scan(workspace, scope, scanLimits).map { sources =>
        val (chunks, limited) = CodeRanking.chunk(sources, maxChunks)
        val keywords          = CodeRanking.keyword(trimmed, chunks)
        val ranked            = semantic.filter(_ => chunks.nonEmpty).map(_.rank(trimmed, chunks))
        val vectors           = ranked.map(_.indices).getOrElse(Vector.empty)
        val order             = if vectors.nonEmpty then CodeRanking.fuse(keywords, vectors) else keywords
        val warning           = ranked.flatMap(_.warning)
        val hits              = previews(chunks, order, trimmed)
        SearchResult(
          if vectors.nonEmpty then "hybrid (Ollama)" else "keyword",
          hits,
          limited || ranked.exists(_.partial),
          warning
        )
      }
  }

  private def previews(chunks: Vector[Chunk], ranked: Vector[Int], query: String): Vector[SearchHit] =
    val selected = mutable.Map.empty[String, Vector[(Int, Int)]]
    ranked.iterator
      .map(chunks)
      .filter(chunk => selected.get(chunk.path).forall(_.size < 2))
      .map { chunk =>
        val lines  = chunk.text.linesIterator.toVector
        val anchor = CodeRanking.previewAnchor(query, lines)
        val from   = math.max(0, anchor - 1)
        val slice  = lines.drop(from).take(8).mkString("\n")
        // A very long preceding line should not hide the matching line from the preview.
        val (offset, preview) =
          if lines(from).length >= 479 && from < anchor then (anchor, lines.drop(anchor).take(8).mkString("\n"))
          else (from, slice)
        val snippet = if preview.length > 480 then preview.take(479) + "…" else preview
        val first   = chunk.startLine + offset
        SearchHit(chunk.path, first, first + snippet.count(_ == '\n'), snippet)
      }
      .filter { hit =>
        val spans    = selected.getOrElse(hit.path, Vector.empty)
        val overlaps = spans.exists((first, last) => first <= hit.endLine && last >= hit.startLine)
        if !overlaps then selected(hit.path) = spans :+ (hit.startLine -> hit.endLine)
        !overlaps
      }
      .take(8)
      .toVector

object CodeSearch:
  def open(cwd: Path, backend: SearchBackend = SearchBackend.Keyword): Either[String, CodeSearch] =
    Workspace.open(cwd).map(inWorkspace(_, backend))

  private[psi] def inWorkspace(workspace: Workspace, backend: SearchBackend): CodeSearch =
    val embedder = backend match
      case SearchBackend.Keyword => None
      case SearchBackend.Ollama  => Some(OllamaEmbeddings.local)
    new CodeSearch(workspace, embedder)
