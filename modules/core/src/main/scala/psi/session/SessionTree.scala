package psi.session

import org.llm4s.llmconnect.model.{ Conversation, Message, UserMessage }

object SessionTree:
  def index(entries: Vector[SessionEntry]): Map[String, SessionEntry] =
    entries.map(e => e.id -> e).toMap

  /** Root-to-leaf path for `leafId`. Empty if the leaf is missing. */
  def pathTo(entries: Vector[SessionEntry], leafId: Option[String]): Vector[SessionEntry] =
    val map = index(entries)
    leafId match
      case None => Vector.empty
      case Some(start) =>
        val buf  = List.newBuilder[SessionEntry]
        val seen = scala.collection.mutable.Set.empty[String]
        var cur  = map.get(start)
        while cur.exists(e => seen.add(e.id)) do
          val e = cur.get
          buf += e
          cur = e.parentId.flatMap(map.get)
        buf.result().reverse.toVector

  def commonAncestor(entries: Vector[SessionEntry], a: String, b: String): Option[String] =
    val inB = pathTo(entries, Some(b)).map(_.id).toSet
    pathTo(entries, Some(a)).map(_.id).reverse.find(inB.contains)

  /** Conversation the LLM should see for the active leaf (compaction + branch summaries applied). */
  def conversation(entries: Vector[SessionEntry], leafId: Option[String]): Conversation =
    Conversation(messagesOn(pathTo(entries, leafId)))

  def messagesOn(path: Vector[SessionEntry]): Vector[Message] =
    val lastCmp = path.zipWithIndex.collect { case (c: CompactionEntry, i) => (c, i) }.lastOption
    val (summaryMsgs, slice) =
      lastCmp match
        case None => (Vector.empty[Message], path)
        case Some((c, idx)) =>
          val keptIdx = c.firstKeptEntryId
            .flatMap(id => Some(path.indexWhere(_.id == id)).filter(_ >= 0))
            .getOrElse(idx)
          val summary = UserMessage(s"<session-summary>\n${c.summary}\n</session-summary>")
          (Vector(summary), path.slice(keptIdx, idx))
    val extras = slice.collect {
      case b: BranchSummaryEntry => UserMessage(s"<branch-summary>\n${b.summary}\n</branch-summary>")
    }
    val msgs = slice.collect { case MessageEntry(_, _, _, message) => message }
    summaryMsgs ++ extras ++ msgs

  def childrenOf(entries: Vector[SessionEntry], id: String): Vector[SessionEntry] =
    entries.filter(_.parentId.contains(id))

  def exists(entries: Vector[SessionEntry], id: String): Boolean =
    entries.exists(_.id == id)
