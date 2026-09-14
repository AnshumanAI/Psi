package psi.runtime

import org.llm4s.llmconnect.model.UserMessage
import psi.PsiError
import psi.session.{ CompactionEntry, LoadedSession, MessageEntry, SessionEntry, SessionIds, SessionStore, SessionTree }

import java.time.Instant

object Compaction:
  final case class Cut(
    firstKeptEntryId: String,
    discarded: Vector[SessionEntry],
    tokensBefore: Int
  )

  def cut(path: Vector[SessionEntry], keepMessages: Int = 4): Either[String, Cut] =
    val msgIdx = path.zipWithIndex.collect { case (_: MessageEntry, i) => i }
    if msgIdx.length < 2 then Left("not enough messages to compact")
    else
      val keepCount        = math.min(keepMessages, msgIdx.length - 1)
      val firstKeptPathIdx = msgIdx(msgIdx.length - keepCount)
      val firstKept        = path(firstKeptPathIdx)
      val discarded        = path.take(firstKeptPathIdx)
      val tokensBefore =
        discarded.collect { case MessageEntry(_, _, _, m) => math.max(1, m.content.length / 4) }.sum
      Right(Cut(firstKept.id, discarded, tokensBefore))

  def fallbackSummary(discarded: Vector[SessionEntry], focus: Option[String]): String =
    val users = discarded.collect { case MessageEntry(_, _, _, m: UserMessage) => m.content.take(240) }
    val focusLine = focus.filter(_.nonEmpty).map(f => s"\nFocus: $f").getOrElse("")
    s"""## Goal
       |${users.headOption.getOrElse("(unknown)")}$focusLine
       |## Constraints & Preferences
       |- Preserve file paths and decisions from the discarded span
       |## Progress
       |${if users.isEmpty then "- (none)" else users.map(u => s"- $u").mkString("\n")}
       |## Decisions
       |- Conversation compacted; details live in the kept tail
       |## Next steps
       |Continue from the kept messages.""".stripMargin

  def run(
    loaded: LoadedSession,
    summarizer: (Vector[SessionEntry], Option[String]) => PsiError.Result[String],
    focus: Option[String],
    keepMessages: Int = 4
  ): PsiError.Result[LoadedSession] =
    val path = SessionTree.pathTo(loaded.entries, loaded.leafId)
    cut(path, keepMessages) match
      case Left(msg) => Left(PsiError.Session(msg))
      case Right(c) =>
        summarizer(c.discarded, focus).flatMap { summary =>
          val entry = CompactionEntry(
            id = SessionIds.next(),
            parentId = loaded.lastParentId,
            timestamp = Instant.now().toString,
            summary = summary,
            tokensBefore = c.tokensBefore,
            firstKeptEntryId = Some(c.firstKeptEntryId)
          )
          SessionStore.append(loaded, entry)
        }
