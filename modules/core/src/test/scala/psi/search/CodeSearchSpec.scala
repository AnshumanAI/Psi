package psi.search

import org.scalatest.funsuite.AnyFunSuite
import psi.tools.Workspace

import java.nio.file.{Files, Path}
import java.nio.file.attribute.DosFileAttributeView
import java.util.concurrent.TimeUnit
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*
import scala.util.Using

class CodeSearchSpec extends AnyFunSuite:
  private def workspace(test: Path => Unit): Unit =
    val dir = Files.createTempDirectory("psi search (fixture) ")
    try test(dir)
    finally
      val paths = Using.resource(Files.walk(dir))(_.iterator().asScala.toVector)
      paths.reverseIterator.foreach { path =>
        if sys.props("os.name").startsWith("Windows") && Files.isRegularFile(path) then
          Files.getFileAttributeView(path, classOf[DosFileAttributeView]).setReadOnly(false)
        Files.deleteIfExists(path)
      }

  private def put(dir: Path, name: String, text: String): Path =
    val file = dir.resolve(name)
    Files.createDirectories(file.getParent)
    Files.writeString(file, text)

  private def get[A](result: Either[String, A]): A = result.fold(fail(_), identity)

  private def fake(answer: String => Array[Double]): Embedder = new Embedder:
    val model = "fixture"
    def embed(inputs: Vector[String], timeoutMillis: Long): Either[String, Vector[Array[Double]]] =
      Right(inputs.map(answer))

  test("keyword ranking boosts exact filenames and symbols and reports original line ranges") {
    workspace { dir =>
      put(dir, "Other.scala", "val notes = \"session store can be passed here\"")
      val lines = Vector.fill(52)("// filler line") :+ "object SessionStore"
      put(dir, "src/SessionStore.scala", lines.mkString("\r\n"))
      val search = get(CodeSearch.open(dir))
      val result = get(search.search("SessionStore"))
      assert(result.backend == "keyword")
      assert(!result.partial)
      val hit = result.hits.head
      assert(hit.path == "src/SessionStore.scala")
      assert(hit.startLine <= 53 && hit.endLine == 53)
      assert(hit.snippet.contains("object SessionStore"))
      assert(get(search.search("session store")).hits.exists(_.path == hit.path))
      assert(get(search.search("telemetry")).hits.isEmpty)
    }
  }

  test("overlapping chunks do not return duplicate previews of the same match") {
    workspace { dir =>
      val lines = Vector.tabulate(55)(i => if i == 27 then "val overlapMarker = 1" else "// filler line")
      put(dir, "Overlap.scala", lines.mkString("\n"))
      val result = get(get(CodeSearch.open(dir)).search("overlapMarker"))
      assert(result.hits.size == 1)
      assert(result.hits.head.startLine <= 28 && result.hits.head.endLine >= 28)
    }
  }

  test("Git-free discovery honors nested ignore rules and does not read a direct ignored path") {
    workspace { dir =>
      put(dir, ".gitignore", "*.local.scala\n!src/Keep.local.scala\nhidden/\n")
      put(dir, "src/.gitignore", "ignored*.scala\n")
      val input = "val marker = 123"
      put(dir, "src/Keep.local.scala", input)
      put(dir, "src/Omit.local.scala", input)
      put(dir, "src/ignoredExtra.scala", input)
      put(dir, "hidden/Leak.scala", input)
      put(dir, "target/Generated.scala", input)
      put(dir, ".env.scala", input)
      put(dir, "credentials.json", input)
      put(dir, "src/binary.scala", input + "\u0000")
      val search = get(CodeSearch.open(dir))
      assert(get(search.search("marker")).hits.map(_.path) == Vector("src/Keep.local.scala"))
      assert(get(search.search("marker", Some("hidden"))).hits.isEmpty)
      assert(get(search.search("marker", Some("src/ignoredExtra.scala"))).hits.isEmpty)
      assert(search.search("marker", Some("..")).isLeft)
      assert(search.search("marker", Some(dir.toString)).isLeft)
      assert(search.search("  ").isLeft)
    }
  }

  test(
    "Git discovery includes tracked and nonignored untracked files, honors ancestor ignores, and skips tracked secrets"
  ) {
    workspace { dir =>
      def git(args: String*): Unit =
        val cmd = new ProcessBuilder((Seq("git", "-C", dir.toString) ++ args)*)
          .redirectOutput(ProcessBuilder.Redirect.DISCARD)
          .redirectError(ProcessBuilder.Redirect.DISCARD)
        cmd.environment().keySet().removeIf(k => k.startsWith("GIT_"))
        val proc = cmd.start()
        try assert(proc.waitFor(5, TimeUnit.SECONDS) && proc.exitValue() == 0)
        finally if proc.isAlive then { proc.destroyForcibly(); () }

      git("init", "--quiet")
      put(dir, ".gitignore", "src/Omit.scala\n")
      put(dir, "src/Omit.scala", "val marker = 1")
      put(dir, "src/Track me.scala", "val marker = 2")
      put(dir, "src/Untracked.scala", "val marker = 3")
      put(dir, ".env.scala", "val marker = 4")
      git("add", "--", "src/Track me.scala", ".env.scala")
      val search = get(CodeSearch.open(dir))
      val paths  = get(search.search("marker")).hits.map(_.path).toSet
      assert(paths == Set("src/Track me.scala", "src/Untracked.scala"))
      assert(get(search.search("marker", Some("src/Track me.scala"))).hits.map(_.path) == Vector("src/Track me.scala"))
      val nested = get(CodeSearch.open(dir.resolve("src")))
      assert(get(nested.search("marker")).hits.map(_.path).toSet == Set("Track me.scala", "Untracked.scala"))
    }
  }

  test("scan and chunk limits report partial results and bound the previews") {
    workspace { dir =>
      put(dir, "A.scala", "val first = 1\n")
      put(dir, "B.scala", "val first = 2\n")
      val workspace = get(Workspace.open(dir))
      val scan      = new CodeSearch(workspace, None, scanLimits = ScanLimits(maxFiles = 1))
      val result    = get(scan.search("first"))
      assert(result.partial && result.hits.map(_.path) == Vector("A.scala"))
      val large   = put(dir, "Long.scala", "val anchor = " + "x" * 3000)
      val line    = get(CodeSearch.open(dir)).search("anchor", Some(large.getFileName.toString))
      val clipped = get(line)
      assert(clipped.partial)
      assert(clipped.hits.head.snippet.length <= 480)
      val byteLimited = new CodeSearch(workspace, None, scanLimits = ScanLimits(maxFileBytes = 100))
      assert(get(byteLimited.search("anchor")).partial)
      val chunkLimited = new CodeSearch(workspace, None, maxChunks = 1)
      assert(get(chunkLimited.search("first")).partial)
    }
  }

  test("vectors retrieve paraphrases, reuse unchanged chunks, and reflect changed and deleted files") {
    workspace { dir =>
      val query  = "Recover the old dialogue"
      val source = put(dir, "Archive.scala", "def loadArchivedSession = cache.read()")
      put(dir, "Socket.scala", "def connectTcp = channel.open()")
      put(dir, ".env.scala", "val doNotIndexSyntheticMarker = 0")
      val inputs = ArrayBuffer.empty[String]
      val embedder = fake { input =>
        inputs += input
        if input == query || input.contains("loadArchivedSession") then Array(1.0, 0.0)
        else Array(0.0, 1.0)
      }
      val search = new CodeSearch(get(Workspace.open(dir)), Some(embedder))
      assert(get(CodeSearch.open(dir)).search(query).exists(_.hits.isEmpty))
      val hybrid = get(search.search(query))
      assert(hybrid.backend.startsWith("hybrid") && !hybrid.partial)
      assert(hybrid.hits.head.path == "Archive.scala")
      assert(!inputs.exists(_.contains("doNotIndexSyntheticMarker")))
      assert(inputs.size == 3)
      assert(get(search.search(query)).hits.head.path == "Archive.scala")
      assert(inputs.size == 4, "warm search should embed only the query")
      // Same size and mtime: the vector cache must use the contents.
      val mtime = Files.getLastModifiedTime(source)
      Files.writeString(source, "def loadArchivedRecipes = cache.read()")
      Files.setLastModifiedTime(source, mtime)
      assert(get(search.search(query)).hits.exists(_.snippet.contains("loadArchivedRecipes")))
      assert(inputs.size == 6, "only the query and edited chunk should be embedded")
      Files.delete(source)
      assert(!get(search.search(query)).hits.exists(_.path == "Archive.scala"))
    }
  }

  test("invalid vectors and unavailable embeddings fall back to keywords with a warning") {
    workspace { dir =>
      put(dir, "SessionStore.scala", "object SessionStore")
      val root    = get(Workspace.open(dir))
      val invalid = fake(input => if input == "SessionStore" then Array(1.0) else Array(1.0, Double.NaN))
      val down = new Embedder:
        val model = "fixture"
        def embed(inputs: Vector[String], timeoutMillis: Long): Either[String, Vector[Array[Double]]] =
          Left("service not running")
      Seq(invalid, down).foreach { embedder =>
        val result = get(new CodeSearch(root, Some(embedder)).search("SessionStore"))
        assert(result.backend == "keyword" && result.partial)
        assert(result.warning.exists(_.contains("using keyword search")))
        assert(result.hits.head.path == "SessionStore.scala")
      }
    }
  }

  test("partial vector coverage retains lexical matches from all scanned chunks") {
    workspace { dir =>
      put(dir, "A.scala", "val first = 1")
      put(dir, "B.scala", "val secondMarker = 2")
      val embedder = new Embedder:
        val model = "fixture"
        def embed(inputs: Vector[String], timeoutMillis: Long): Either[String, Vector[Array[Double]]] =
          if inputs.exists(_.startsWith("B.scala")) then Left("embedding time budget reached")
          else Right(inputs.map(_ => Array(1.0)))
      val search =
        new CodeSearch(get(Workspace.open(dir)), Some(embedder), embeddingLimits = EmbeddingLimits(batchSize = 1))
      val result = get(search.search("secondMarker"))
      assert(result.backend.startsWith("hybrid") && result.partial)
      assert(result.warning.exists(_.contains("1/2 chunks")))
      assert(result.hits.exists(_.path == "B.scala"))
    }
  }
