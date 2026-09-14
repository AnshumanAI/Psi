package psi.cli

import cats.syntax.all.*
import com.monovore.decline.*
import psi.PsiError
import psi.PsiVersion
import psi.print.PrintMode
import psi.rpc.RpcMode
import psi.runtime.AgentSession
import psi.session.{ LoadedSession, SessionStore }
import psi.tui.PsiTuiApp

import java.nio.file.{ Path, Paths }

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
  version: Boolean
):
  def mode: Mode =
    if rpc then Mode.Rpc
    else if printPrompt.isDefined then Mode.Print
    else Mode.Interactive

object PsiMain extends CommandApp(
      name = "psi",
      header = "Psi - a Scala coding-agent harness (Pi-style, built on llm4s)",
      main = PsiCommand.opts.map(PsiCommand.run)
    )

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

  val opts: Opts[Options] =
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
      versionOpt
    ).mapN(Options.apply)

  def run(options: Options): Unit =
    if options.version then
      println(s"psi ${PsiVersion.value}")
    else
      execute(options) match
        case Left(err) =>
          System.err.println(err.formatted)
          sys.exit(1)
        case Right(()) => ()

  private def execute(options: Options): PsiError.Result[Unit] =
    val cwd = Paths.get("").toAbsolutePath.normalize()
    for
      existing <- resolveExisting(cwd, options)
      session  <- AgentSession.create(cwd, persist = !options.noSession, existing, options.name)
      _ <- options.mode match
        case Mode.Print =>
          val prompt =
            sys.env.get("PSI_PROMPT").filter(_.nonEmpty).orElse(options.printPrompt).getOrElse("")
          PrintMode.run(session, prompt, options.json)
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
    else if options.sessionRef.isDefined then
      loadRef(cwd, options.sessionRef.get).map(Some(_))
    else if options.continueRecent || options.resume then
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
