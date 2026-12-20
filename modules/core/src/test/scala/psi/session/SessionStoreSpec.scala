package psi.session

import org.llm4s.llmconnect.model.UserMessage
import org.scalatest.funsuite.AnyFunSuite
import psi.PsiError

import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime

class SessionStoreSpec extends AnyFunSuite:
  private def get[A](result: PsiError.Result[A]): A = result.fold(err => fail(err.formatted), identity)

  test("rename survives reload, and a named fork does not inherit source rename events") {
    val cwd      = Files.createTempDirectory("psi-session-rename-")
    val src      = get(SessionStore.create(cwd, Some("original")))
    val chat     = get(SessionStore.appendMessage(src, UserMessage("hello")))
    val renamed  = get(SessionStore.rename(chat, "renamed"))
    val reopened = get(SessionStore.load(renamed.path))
    assert(reopened.header.name.contains("renamed"))
    assert(reopened.conversation.messages.map(_.content) == Seq("hello"))
    assert(get(SessionStore.list(cwd)).head.header.name.contains("renamed"))

    val fork = get(SessionStore.fork(reopened, cwd, reopened.leafId, Some("different")))
    assert(get(SessionStore.load(fork.path)).header.name.contains("different"))
  }

  test("damaged and empty incidental files do not prevent continuing a valid chat") {
    val cwd     = Files.createTempDirectory("psi-session-browse-")
    val earlier = get(SessionStore.create(cwd, None))
    val chat    = get(SessionStore.appendMessage(earlier, UserMessage("keep")))
    val empty   = get(SessionStore.create(cwd, None))
    Files.setLastModifiedTime(empty.path, FileTime.fromMillis(System.currentTimeMillis() + 1000))
    val damaged = Files.writeString(SessionStore.dirFor(cwd).resolve("damaged.jsonl"), "broken")

    assert(get(SessionStore.mostRecent(cwd)).exists(_.header.id == chat.header.id))
    assert(get(SessionStore.list(cwd)).map(_.header.id).toSet == Set(chat.header.id, empty.header.id))
    assert(SessionStore.find(cwd, damaged.toString).left.toOption.exists(_.formatted.contains("damaged.jsonl:1")))
    assert(SessionStore.find(cwd, " ").isLeft)
  }

  test("session prefixes must identify exactly one file; a full id wins") {
    val cwd = Files.createTempDirectory("psi-session-prefix-")
    val dir = Files.createDirectories(SessionStore.dirFor(cwd))
    def write(id: String): Path =
      val h = SessionHeader.create(cwd.toString, None).copy(id = id)
      Files.writeString(dir.resolve(s"$id.jsonl"), SessionCodec.writeHeader(h))

    write("1234-alpha")
    write("1234-other")
    assert(SessionStore.find(cwd, "1234").left.toOption.exists(_.formatted.contains("ambiguous")))
    assert(get(SessionStore.find(cwd, "1234-a")).exists(_.header.id == "1234-alpha"))
    assert(get(SessionStore.find(cwd, "1234-alpha")).exists(_.header.id == "1234-alpha"))
  }
