package psi.runtime

import cats.data.Kleisli
import psi.PsiError
import psi.graph.Graph
import psi.session.{ BranchSummaryEntry, SessionIds, SessionStore }

import java.time.Instant

object SessionOps:
  type Op = Graph.Node[SessionState]

  def enqueueSteer(text: String): Op =
    Graph.pure(_.enqueueSteer(text))

  def enqueueFollowUp(text: String): Op =
    Graph.pure(_.enqueueFollowUp(text))

  def clearQueue: Op =
    Graph.pure(_.clearQueue)

  def setLeaf(id: String): Op =
    Kleisli { state =>
      state.loaded match
        case None => Left(PsiError.Session("no session to navigate"))
        case Some(loaded) =>
          SessionStore.setLeaf(loaded, id).map(next => state.copy(loaded = Some(next), agent = None))
    }

  def setLeafWithSummary(id: String, fromLeaf: Option[String], summary: String): Op =
    Kleisli { state =>
      state.loaded match
        case None => Left(PsiError.Session("no session to navigate"))
        case Some(loaded) =>
          for
            moved <- SessionStore.setLeaf(loaded, id)
            entry = BranchSummaryEntry(
              id = SessionIds.next(),
              parentId = Some(id),
              timestamp = Instant.now().toString,
              summary = summary,
              fromId = fromLeaf
            )
            appended <- SessionStore.append(moved, entry)
          yield state.copy(loaded = Some(appended), agent = None)
    }

  def fork(atLeaf: Option[String], name: Option[String]): Op =
    Kleisli { state =>
      state.loaded match
        case None => Left(PsiError.Session("no session to fork"))
        case Some(loaded) =>
          SessionStore.fork(loaded, state.cwd, atLeaf, name).map { next =>
            state.copy(loaded = Some(next), agent = None, steering = Vector.empty, followUp = Vector.empty)
          }
    }

  def cloneBranch(name: Option[String]): Op =
    Kleisli { state =>
      state.loaded match
        case None => Left(PsiError.Session("no session to clone"))
        case Some(loaded) =>
          SessionStore.cloneBranch(loaded, state.cwd, name).map { next =>
            state.copy(loaded = Some(next), agent = None, steering = Vector.empty, followUp = Vector.empty)
          }
    }

  def setThinking(level: ThinkingLevel): Op =
    Graph.pure(_.copy(thinking = level))
