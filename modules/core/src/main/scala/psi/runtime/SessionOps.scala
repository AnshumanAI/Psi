package psi.runtime

import cats.data.Kleisli
import psi.PsiError
import psi.graph.Graph
import psi.session.SessionStore

object SessionOps:
  type Op = Graph.Node[SessionState]

  def setLeaf(id: String): Op =
    Kleisli { state =>
      state.loaded match
        case None => Left(PsiError.Session("no session to navigate"))
        case Some(loaded) =>
          SessionStore.setLeaf(loaded, id).map(next => state.copy(loaded = Some(next), agent = None))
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
