package psi.search

import org.eclipse.jgit.ignore.IgnoreNode
import psi.tools.Workspace

import java.io.ByteArrayInputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.FileVisitResult.*
import java.nio.file.LinkOption.NOFOLLOW_LINKS
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitOption, FileVisitResult, Files, Path, SimpleFileVisitor}
import java.util.{EnumSet, Locale}
import java.util.concurrent.{FutureTask, TimeUnit, TimeoutException}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}
import scala.util.control.NonFatal

final private[search] case class Source(path: String, text: String)
final private[search] case class Sources(files: Vector[Source], partial: Boolean)
final private[search] case class ScanLimits(
    maxEntries: Int = 20000,
    maxFiles: Int = 1000,
    maxFileBytes: Int = 192 * 1024,
    maxTotalBytes: Int = 8 * 1024 * 1024,
    maxMillis: Long = 3000
)

private[search] object WorkspaceSources:
  private val MaxDepth      = 32
  private val MaxPathChars  = 512
  private val MaxIgnoreSize = 64 * 1024
  private val MaxGitOutput  = 2 * 1024 * 1024
  private val SkippedDirs = Set(
    ".git",
    ".hg",
    ".svn",
    ".psi",
    ".ssh",
    ".aws",
    ".gnupg",
    ".kube",
    ".idea",
    ".gradle",
    ".bsp",
    ".metals",
    ".bloop",
    ".venv",
    "node_modules",
    "target",
    "dist",
    "build",
    "out",
    "coverage",
    "vendor",
    "__pycache__"
  )
  private val SensitiveNames = Set(
    "id_rsa",
    "id_dsa",
    "id_ecdsa",
    "id_ed25519",
    "credentials",
    "credentials.json",
    "secrets.json",
    "secrets.yml",
    "secrets.yaml",
    "secrets.toml",
    "secrets.properties",
    ".netrc",
    ".npmrc",
    ".pypirc"
  )
  private val SensitiveEndings = Set("pem", "key", "p12", "pfx", "keystore", "jks", "kdbx")
  private val TextEndings = Set(
    "scala",
    "sbt",
    "sc",
    "java",
    "kt",
    "kts",
    "groovy",
    "js",
    "jsx",
    "mjs",
    "cjs",
    "ts",
    "tsx",
    "vue",
    "svelte",
    "py",
    "rb",
    "php",
    "pl",
    "go",
    "rs",
    "c",
    "h",
    "cc",
    "cpp",
    "hpp",
    "cs",
    "fs",
    "fsx",
    "swift",
    "dart",
    "ex",
    "exs",
    "erl",
    "hs",
    "clj",
    "cljs",
    "lua",
    "r",
    "sh",
    "bash",
    "zsh",
    "fish",
    "ps1",
    "cmd",
    "bat",
    "sql",
    "proto",
    "graphql",
    "html",
    "css",
    "scss",
    "md",
    "mdx",
    "rst",
    "txt",
    "adoc",
    "xml",
    "toml",
    "json",
    "jsonc",
    "yaml",
    "yml",
    "conf",
    "ini",
    "cfg",
    "properties",
    "tf",
    "nix",
    "gradle"
  )
  private val TextNames = Set(
    "readme",
    "license",
    "makefile",
    "dockerfile",
    "containerfile",
    "justfile",
    "gemfile",
    "rakefile",
    "jenkinsfile",
    "build",
    "workspace",
    "procfile"
  )
  private val SkippedFiles = Set(
    "package-lock.json",
    "pnpm-lock.yaml",
    "yarn.lock",
    "composer.lock",
    "poetry.lock",
    "cargo.lock"
  )

  private case class Listing(paths: Vector[Path], partial: Boolean)

  def scan(workspace: Workspace, rawScope: Option[String], limits: ScanLimits): Either[String, Sources] =
    val root     = workspace.root
    val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(limits.maxMillis)
    for
      scope <- scopePath(workspace, rawScope)
      listing <-
        if gitWorktree(root) then gitList(root, scope, limits, deadline)
        else walk(workspace, scope, limits, deadline)
    yield readSources(workspace, listing, limits, deadline)

  private def scopePath(workspace: Workspace, raw: Option[String]): Either[String, Path] = raw match
    case None => Right(workspace.root)
    case Some(value) =>
      val root = workspace.root
      for
        relative <- Try(root.getFileSystem.getPath(value)).toEither.left.map(_ => "Invalid search path")
        _ <- Either.cond(
          !value.isBlank && relative.getRoot == null && !relative.normalize().startsWith(".."),
          (),
          "Search path must be relative to the workspace"
        )
        resolved <- workspace.resolve(value)
        candidate = root.resolve(relative).normalize()
        _ <- Either.cond(
          resolved == candidate && !excluded(root.relativize(candidate)) &&
            (Files.isDirectory(candidate, NOFOLLOW_LINKS) || Files.isRegularFile(candidate, NOFOLLOW_LINKS)),
          (),
          "Search path does not exist, is excluded, or goes through a link"
        )
      yield candidate

  private def lower(value: String): String = value.toLowerCase(Locale.ROOT)
  private def ending(name: String): String = name.substring(name.lastIndexOf('.') + 1)
  private def portable(path: Path): String = path.iterator().asScala.mkString("/")

  private def excluded(relative: Path): Boolean =
    relative.iterator().asScala.exists { part =>
      val name = lower(part.toString)
      SkippedDirs(name) || SensitiveNames(name) || name == ".env" || name.startsWith(".env.") ||
      name.startsWith("credentials.") || SensitiveEndings(ending(name))
    }

  private def sourceName(path: Path): Boolean =
    val name = lower(path.getFileName.toString)
    !SkippedFiles(name) && !name.contains(".min.") &&
    (TextEndings(ending(name)) || TextNames(name))

  private def gitWorktree(root: Path): Boolean =
    Iterator
      .iterate(root)(_.getParent)
      .takeWhile(_ != null)
      .exists(p => Files.exists(p.resolve(".git"), NOFOLLOW_LINKS))

  // Take an absolute binary from PATH, not an executable from the workspace or a relative PATH entry.
  private def gitExecutable(root: Path): Option[Path] =
    val exe = if sys.props.getOrElse("os.name", "").startsWith("Windows") then "git.exe" else "git"
    // System.getenv preserves the OS's case-insensitive lookup for "Path" on Windows.
    Option(System.getenv("PATH"))
      .getOrElse("")
      .split(java.io.File.pathSeparator, -1)
      .iterator
      .flatMap(entry =>
        Try(Path.of(entry.stripPrefix("\"").stripSuffix("\""))).toOption
          .filter(_.isAbsolute)
          .flatMap(p => Try(p.resolve(exe).toRealPath()).toOption)
      )
      .find(p => !p.startsWith(root) && Files.isRegularFile(p, NOFOLLOW_LINKS) && Files.isExecutable(p))

  private def gitList(root: Path, scope: Path, limits: ScanLimits, deadline: Long): Either[String, Listing] =
    gitExecutable(root).toRight("Git is needed on PATH to honor ignore rules in this worktree").flatMap { git =>
      val pathspec = if scope == root then "." else portable(root.relativize(scope))
      val builder = new ProcessBuilder(
        git.toString,
        "--no-pager",
        "-C",
        root.toString,
        "--literal-pathspecs",
        "-c",
        "core.fsmonitor=false",
        "-c",
        "core.untrackedCache=false",
        "ls-files",
        "-z",
        "--cached",
        "--others",
        "--exclude-standard",
        "--",
        pathspec
      )
        .directory(git.getParent.toFile)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
      builder.environment().keySet().removeIf(key => key.toUpperCase(Locale.ROOT).startsWith("GIT_"))
      builder.environment().put("GIT_OPTIONAL_LOCKS", "0")
      builder.environment().put("GIT_TERMINAL_PROMPT", "0")
      try
        val proc = builder.start()
        try
          proc.getOutputStream.close()
          val read =
            new FutureTask[Array[Byte]](() => Using.resource(proc.getInputStream)(_.readNBytes(MaxGitOutput + 1)))
          val worker = new Thread(read, "psi-search-git")
          worker.setDaemon(true)
          worker.start()
          val bytes     = read.get(math.max(1L, deadline - System.nanoTime()), TimeUnit.NANOSECONDS)
          val outputCap = bytes.length > MaxGitOutput
          if !outputCap && !proc.waitFor(math.max(1L, deadline - System.nanoTime()), TimeUnit.NANOSECONDS) then
            Left("Git file discovery timed out; try narrowing the search path")
          else if !outputCap && proc.exitValue() != 0 then
            Left("Git could not list the worktree; search will not bypass its ignore rules")
          else
            // Ignore a partial trailing path if the byte cap was reached.
            val records = new String(bytes, 0, math.min(bytes.length, MaxGitOutput), UTF_8).split("\u0000", -1)
            val files = records.iterator
              .take(math.min(records.length - 1, limits.maxEntries))
              .filterNot(_.contains('\ufffd'))
              .flatMap(name => Try(root.resolve(name).normalize()).toOption)
              .filter(p => p.startsWith(scope) && p != root)
              .filter(p => sourceName(p) && !excluded(root.relativize(p)))
              .toVector
              .distinct
              .sorted
            Right(Listing(files, outputCap || records.length - 1 > limits.maxEntries))
        finally if proc.isAlive then { proc.destroyForcibly(); () }
      catch
        case _: TimeoutException => Left("Git file discovery timed out; try narrowing the search path")
        case _: InterruptedException =>
          Thread.currentThread().interrupt()
          Left("Workspace search interrupted")
        case NonFatal(_) => Left("Could not read the Git worktree file list")
    }

  private def walk(
      workspace: Workspace,
      scope: Path,
      limits: ScanLimits,
      deadline: Long
  ): Either[String, Listing] = Try {
    val root    = workspace.root
    val list    = Vector.newBuilder[Path]
    var nodes   = List.empty[(Path, IgnoreNode)]
    var seen    = 0
    var partial = false

    def outOfBudget(): Boolean =
      seen += 1
      val stopped = seen > limits.maxEntries || System.nanoTime() >= deadline
      partial ||= stopped
      stopped

    def ignored(path: Path, directory: Boolean): Boolean =
      nodes.iterator
        .flatMap { (base, rules) =>
          Option(rules.checkIgnored(portable(base.relativize(path)), directory))
        }
        .take(1)
        .exists(_.booleanValue())

    Files.walkFileTree(
      root,
      EnumSet.noneOf(classOf[FileVisitOption]),
      MaxDepth,
      new SimpleFileVisitor[Path]:
        override def preVisitDirectory(path: Path, attributes: BasicFileAttributes): FileVisitResult =
          if outOfBudget() then TERMINATE
          else if path != root && (
              !(path.startsWith(scope) || scope.startsWith(path)) ||
                excluded(root.relativize(path)) || ignored(path, directory = true) || !canonical(workspace, path)
            )
          then SKIP_SUBTREE
          else
            val rules = path.resolve(".gitignore")
            if Files.notExists(rules, NOFOLLOW_LINKS) || Files.isSymbolicLink(rules) then CONTINUE
            else if !Files.isRegularFile(rules, NOFOLLOW_LINKS) then
              partial = true
              SKIP_SUBTREE
            else
              // Do not index a subtree if its ignore rules could not be read in full.
              val parsed = Try {
                val bytes = boundedBytes(rules, MaxIgnoreSize)
                require(bytes.length <= MaxIgnoreSize)
                val node = new IgnoreNode()
                Using.resource(new ByteArrayInputStream(bytes))(node.parse)
                node
              }
              parsed.fold(
                _ => { partial = true; SKIP_SUBTREE },
                node => { nodes = (path -> node) :: nodes; CONTINUE }
              )

        override def visitFile(path: Path, attributes: BasicFileAttributes): FileVisitResult =
          if outOfBudget() then TERMINATE
          else
            if path.startsWith(scope) && !excluded(root.relativize(path)) then
              if attributes.isDirectory && !ignored(path, directory = true) then partial = true
              else if attributes.isRegularFile && sourceName(path) && !ignored(path, directory = false) then
                list += path
            CONTINUE

        override def visitFileFailed(path: Path, error: java.io.IOException): FileVisitResult =
          if outOfBudget() then TERMINATE
          else
            if path.startsWith(scope) || scope.startsWith(path) then partial = true
            CONTINUE

        override def postVisitDirectory(path: Path, error: java.io.IOException): FileVisitResult =
          if nodes.headOption.exists(_._1 == path) then nodes = nodes.tail
          if error != null then partial = true
          CONTINUE
    )
    Listing(list.result().sorted, partial)
  }.toEither.left.map(_ => "Could not enumerate workspace sources")

  private def canonical(workspace: Workspace, file: Path): Boolean =
    workspace.resolve(portable(workspace.root.relativize(file))).contains(file)

  private def boundedBytes(path: Path, maxBytes: Int): Array[Byte] =
    Using.resource(Files.newInputStream(path, NOFOLLOW_LINKS))(_.readNBytes(maxBytes + 1))

  private def readSources(workspace: Workspace, listing: Listing, limits: ScanLimits, deadline: Long): Sources =
    val results = Vector.newBuilder[Source]
    val paths   = listing.paths.iterator
    var partial = listing.partial
    var files   = 0
    var bytes   = 0
    while paths.hasNext && files < limits.maxFiles && bytes < limits.maxTotalBytes && System.nanoTime() < deadline do
      val path = paths.next()
      val name = portable(workspace.root.relativize(path))
      if Files.isRegularFile(path, NOFOLLOW_LINKS) && canonical(workspace, path) then
        files += 1
        val allowance = math.min(limits.maxFileBytes, limits.maxTotalBytes - bytes)
        if name.length > MaxPathChars then partial = true
        else
          Try {
            if Files.size(path) > allowance then partial = true
            else
              val content = boundedBytes(path, allowance)
              bytes += math.min(content.length, allowance)
              if content.length > allowance then partial = true
              else if !content.contains(0.toByte) then
                // Strict decoding keeps non-UTF-8 and binary-like files out of the index.
                val text = Try(UTF_8.newDecoder().decode(ByteBuffer.wrap(content)).toString).toOption
                text.foreach(s => results += Source(name, s))
          }.failed.foreach(_ => partial = true)
    Sources(results.result(), partial || paths.hasNext)
