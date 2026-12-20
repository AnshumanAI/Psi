package psi.cli

import cats.syntax.all.*
import com.monovore.decline.*
import psi.PsiError
import psi.PsiVersion
import psi.print.PrintMode
import psi.rpc.RpcMode
import psi.runtime.AgentSession
import psi.search.{CodeSearch, SearchBackend}
import psi.session.{LoadedSession, SessionStore}
import psi.tools.ToolMode
import psi.tui.PsiTuiApp

import java.nio.file.{Path, Paths}

enum Mode:
  case Interactive
  case Print
  case Rpc

final case class Options(
    printPrompt: Option[String],
    json: Boolean,
    rpc: Boolean,
    continueRecent: Boolean,
    resume: Boolean,
    noSession: Boolean,
    name: Option[String],
    sessionRef: Option[String],
    forkRef: Option[String],
    version: Boolean,
    doctor: Boolean,
    provider: Option[String],
    toolMode: ToolMode,
    searchQuery: Option[String],
    searchPath: Option[String],
    searchBackend: SearchBackend
):
  def recent: Boolean = continueRecent || resume

  def mode: Mode =
    if rpc then Mode.Rpc
    else if printPrompt.isDefined then Mode.Print
    else Mode.Interactive

object PsiMain:
  def main(args: Array[String]): Unit =
    PsiCommand.command.parse(args.toIndexedSeq, sys.env) match
      case Right(options)                    => PsiCommand.run(options)
      case Left(help) if help.errors.isEmpty => println(help)
      case Left(error) =>
        System.err.println(error)
        sys.exit(2)

object PsiCommand:
  private val printOpt =
    Opts.option[String]("print", short = "p", help = "Run one prompt non-interactively and exit").orNone

  private val jsonOpt =
    Opts.flag("json", help = "With --print, emit JSONL events").orFalse

  private val rpcOpt =
    Opts.flag("rpc", help = "JSONL RPC on stdin/stdout").orFalse

  private val continueOpt =
    Opts.flag("continue", short = "c", help = "Continue the most recent session for this directory").orFalse

  private val resumeOpt =
    Opts.flag("resume", short = "r", help = "Resume the most recent session for this directory").orFalse

  private val noSessionOpt =
    Opts.flag("no-session", help = "Do not persist a session file").orFalse

  private val nameOpt =
    Opts.option[String]("name", short = "n", help = "Session display name").orNone

  private val sessionOpt =
    Opts.option[String]("session", help = "Load a session file path or id").orNone

  private val forkOpt =
    Opts.option[String]("fork", help = "Fork a session file path or id into a new session").orNone

  private val versionOpt =
    Opts.flag("version", help = "Print version and exit").orFalse

  private val doctorOpt =
    Opts.flag("doctor", help = "Check local setup without contacting a model provider").orFalse

  private val providerOpt =
    Opts.option[String]("provider", help = "Select a named provider for this invocation").orNone

  private val toolModeOpt =
    Opts
      .option[String]("tools", help = s"Tool access: ${ToolMode.names} (default: read-only; shell is unsandboxed)")
      .mapValidated(raw => ToolMode.parse(raw).toValidatedNel)
      .withDefault(ToolMode.ReadOnly)

  private val searchOpt =
    Opts.option[String]("search", help = "Search workspace code without a chat provider or a session").orNone

  private val searchPathOpt =
    Opts.option[String]("search-path", help = "With --search, restrict results to a workspace-relative path").orNone

  private val searchBackendOpt =
    Opts
      .option[String]("search-backend", help = "Code search backend: keyword (default) or ollama (local hybrid)")
      .mapValidated(raw => SearchBackend.parse(raw).toValidatedNel)
      .withDefault(SearchBackend.Keyword)

  private val opts: Opts[Options] =
    (
      printOpt,
      jsonOpt,
      rpcOpt,
      continueOpt,
      resumeOpt,
      noSessionOpt,
      nameOpt,
      sessionOpt,
      forkOpt,
      versionOpt,
      doctorOpt,
      providerOpt,
      toolModeOpt,
      searchOpt,
      searchPathOpt,
      searchBackendOpt
    ).mapN(Options.apply).mapValidated(o => validate(o).toValidatedNel)

  val command: Command[Options] = Command("psi", "Psi - a local coding agent built in Scala")(opts)

  private def validate(o: Options): Either[String, Options] =
    val hasSessionSelector = o.recent || o.sessionRef.isDefined || o.forkRef.isDefined
    if o.searchPath.isDefined && o.searchQuery.isEmpty then Left("--search-path requires --search")
    else if o.searchQuery.exists(_.isBlank) then Left("--search requires a non-empty query")
    else if o.searchQuery.isDefined &&
      (o.rpc || o.printPrompt.isDefined || o.json || hasSessionSelector || o.noSession ||
        o.name.isDefined || o.version || o.doctor || o.provider.isDefined || o.toolMode != ToolMode.ReadOnly)
    then Left("--search runs without a chat provider or session; use only search options")
    else if o.rpc && o.printPrompt.isDefined then Left("--rpc and --print cannot be combined")
    else if o.json && o.printPrompt.isEmpty then Left("--json requires --print")
    else if List(o.recent, o.sessionRef.isDefined, o.forkRef.isDefined).count(identity) > 1 then
      Left("Choose just one of --continue/--resume, --session, and --fork")
    else if o.noSession && (hasSessionSelector || o.name.isDefined) then
      Left("--no-session cannot be combined with session selection or naming")
    else if o.name.isDefined && (o.recent || o.sessionRef.isDefined) then
      Left("--name is for a new or forked session; use /name to rename a saved session")
    else if o.doctor && (o.rpc || o.printPrompt.isDefined || hasSessionSelector || o.noSession || o.name.isDefined || o.version)
    then Left("--doctor accepts setup options, not run or session options")
    else Right(o)

  def run(options: Options): Unit =
    if options.version then println(s"psi ${PsiVersion.value}")
    else if options.doctor then
      val report = Doctor.inspect(Paths.get("").toAbsolutePath.normalize(), options, sys.env.toMap)
      println(report.lines.mkString("\n"))
      if !report.ready then sys.exit(1)
    else
      val result = options.searchQuery match
        case Some(query) =>
          CodeSearch
            .open(Paths.get(""), options.searchBackend)
            .flatMap(_.search(query, options.searchPath))
            .left
            .map(PsiError.Tool.apply)
            .map(result => println(result.text))
        case None => execute(options)
      result match
        case Left(err) =>
          System.err.println(err.formatted)
          sys.exit(1)
        case Right(()) => ()

  private def execute(options: Options): PsiError.Result[Unit] =
    val cwd = Paths.get("").toAbsolutePath.normalize()
    val prompt = options.printPrompt
      .filterNot(_.isBlank)
      .orElse(sys.env.get("PSI_PROMPT").filterNot(_.isBlank))
    for
      _        <- Either.cond(options.mode != Mode.Print || prompt.nonEmpty, (), PsiError.Protocol("empty prompt"))
      existing <- resolveExisting(cwd, options)
      session <- AgentSession.create(
        cwd,
        persist = !options.noSession,
        existing,
        options.name,
        toolMode = options.toolMode,
        requestedProvider = options.provider,
        searchBackend = options.searchBackend
      )
      _ <- options.mode match
        case Mode.Print =>
          PrintMode.run(session, prompt.getOrElse(""), options.json)
        case Mode.Rpc =>
          RpcMode.run(session)
        case Mode.Interactive =>
          Right(PsiTuiApp.run(session))
    yield ()

  private def resolveExisting(cwd: Path, options: Options): PsiError.Result[Option[LoadedSession]] =
    if options.noSession then Right(None)
    else if options.forkRef.isDefined then
      loadRef(cwd, options.forkRef.get).flatMap { src =>
        SessionStore.fork(src, cwd, src.leafId, options.name).map(Some(_))
      }
    else if options.sessionRef.isDefined then loadRef(cwd, options.sessionRef.get).map(Some(_))
    else if options.recent then
      SessionStore.mostRecent(cwd).flatMap {
        case Some(s) => Right(Some(s))
        case None    => Left(PsiError.Session("no previous session for this directory"))
      }
    else Right(None)

  private def loadRef(cwd: Path, pathOrId: String): PsiError.Result[LoadedSession] =
    SessionStore.find(cwd, pathOrId).flatMap {
      case Some(s) => Right(s)
      case None    => Left(PsiError.Session(s"session not found: $pathOrId"))
    }
