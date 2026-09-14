package psi.tui

import org.llm4s.agent.streaming.AgentEvent
import psi.tui.PsiTuiModel.{ Model, Msg }
import termflow.tui.*
import termflow.tui.Tui.*
import termflow.tui.TuiPrelude.*

import scala.concurrent.{ ExecutionContext, Future }

object PsiTuiUpdate:
  def apply(model: Model, msg: Msg, ctx: RuntimeCtx[Msg])(using ExecutionContext): Tui[Model, Msg] =
    msg match
      case Msg.Resize(w, h) =>
        retail(model.copy(width = w, height = h)).tui
      case Msg.ConsoleInputKey(key) =>
        handleKey(model, key, ctx)
      case Msg.ConsoleInputError(err) =>
        model.copy(status = Option(err.getMessage).getOrElse("input error")).tui
      case Msg.NoOp =>
        model.tui
      case Msg.Submit(text) =>
        submit(model, text, ctx)
      case Msg.AppendHelp =>
        append(model, Entry(Role.Status, helpText)).tui
      case Msg.PumpTick =>
        pump(model).tui
      case Msg.RunComplete(gen) =>
        finish(model, gen, ok = true, "ready")
      case Msg.RunFailed(gen, message) =>
        finish(model, gen, ok = false, message)
      case Msg.ScrollBy(delta) =>
        scroll(model, delta).tui
      case Msg.ScrollToEnd =>
        model.copy(scrollOffset = PsiTuiView.maxScroll(model), autoTail = true).tui
      case Msg.Quit =>
        Tui(model, Cmd.Exit)

  private def handleKey(model: Model, key: KeyDecoder.InputKey, ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
    val page = PsiTuiView.transcriptHeight(model)
    key match
      case KeyDecoder.InputKey.PageUp   => scroll(model, -page).tui
      case KeyDecoder.InputKey.PageDown => scroll(model, page).tui
      case KeyDecoder.InputKey.End =>
        model.copy(scrollOffset = PsiTuiView.maxScroll(model), autoTail = true).tui
      case KeyDecoder.InputKey.Ctrl('C') => Tui(model, Cmd.Exit)
      case KeyDecoder.InputKey.Escape =>
        model.pending match
          case Pending.Idle => Tui(model, Cmd.Exit)
          case Pending.Running(_) =>
            model.session.abort()
            model.copy(status = "aborting…").tui
      case _ =>
        val (nextPrompt, maybeCmd) =
          PromptHistory.handleKey[Msg](model.prompt, key)(parseSubmit(model))
        maybeCmd match
          case Some(cmd) => Tui(model.copy(prompt = nextPrompt), cmd)
          case None      => model.copy(prompt = nextPrompt).tui

  private def parseSubmit(model: Model)(line: PromptLine): Result[Msg] =
    line.value.trim match
      case ""                => Right(Msg.NoOp)
      case "/quit" | "/exit" => Right(Msg.Quit)
      case "/help"           => Right(Msg.AppendHelp)
      case "/session" =>
        val snap = model.session.snapshot
        Right(
          Msg.Submit(
            s"__ui__/session ${snap.session.map(_.path.toString).getOrElse("ephemeral")} ${snap.usageLine}"
          )
        )
      case "/compact" => Right(Msg.Submit("/compact"))
      case "/new"     => Right(Msg.Submit("/new"))
      case s if s.startsWith("/") =>
        Left(TermFlowError.CommandError(s"unknown command: $s"))
      case other => Right(Msg.Submit(other))

  private def submit(model: Model, text: String, ctx: RuntimeCtx[Msg])(using ExecutionContext): Tui[Model, Msg] =
    text match
      case s if s.startsWith("__ui__/session") =>
        append(model, Entry(Role.Status, s.stripPrefix("__ui__/session ").trim)).tui
      case "/compact" =>
        model.session.compact() match
          case Left(err) => model.copy(status = err.formatted).tui
          case Right(_)  => append(model.copy(status = "compacted"), Entry(Role.Status, "conversation compacted")).tui
      case "/new" =>
        model.session.newSession(None) match
          case Left(err) => model.copy(status = err.formatted).tui
          case Right(_) =>
            model
              .copy(
                entries = Vector(Entry(Role.Status, "new session")),
                status = "new session",
                pending = Pending.Idle
              )
              .tui
      case prompt =>
        model.pending match
          case Pending.Running(_) =>
            model.session.steer(prompt) match
              case Left(err) => model.copy(status = err.formatted).tui
              case Right(_) =>
                append(model, Entry(Role.Status, s"queued steer: $prompt")).copy(status = "steer queued").tui
          case Pending.Idle =>
            startTurn(model, prompt, ctx)

  private def startTurn(model: Model, prompt: String, ctx: RuntimeCtx[Msg])(using ExecutionContext): Tui[Model, Msg] =
        val gen  = model.generation + 1
        val pump = new EventPump
        Sub.Every(40L, () => Msg.PumpTick, ctx)
        val next = append(model, Entry(Role.User, prompt)).copy(
          pending = Pending.Running(gen),
          generation = gen,
          pump = pump,
          status = "running…",
          autoTail = true
        )
        val task: AsyncResult[Unit] = Future {
          next.session.prompt(prompt, ev => pump.offer(ev)) match
            case Right(_)  => Right(())
            case Left(err) => Left(TermFlowError.Unexpected(err.formatted, None))
        }
        val cmd = Cmd.asyncResult[Unit, Msg](
          task = task,
          onSuccess = (_: Unit) => Msg.RunComplete(gen),
          onError = err => Msg.RunFailed(gen, err.toString)
        )
        Tui(next, cmd)

  private def pump(model: Model): Model =
    model.pending match
      case Pending.Running(_) =>
        val events = model.pump.drain()
        if events.isEmpty then model
        else retail(events.foldLeft(model)(applyEvent))
      case Pending.Idle => model

  private def applyEvent(model: Model, ev: AgentEvent): Model =
    ev match
      case AgentEvent.TextDelta(delta, _) =>
        appendToAssistant(model, delta)
      case AgentEvent.ToolCallStarted(_, name, args, _) =>
        append(model, Entry(Role.Tool, s"$name $args"))
      case AgentEvent.ToolCallCompleted(_, name, result, success, _, _) =>
        val flag = if success then "ok" else "err"
        append(model, Entry(Role.Tool, s"$name $flag ${result.take(240)}"))
      case AgentEvent.AgentFailed(error, _, _) =>
        append(model, Entry(Role.Status, error.formatted))
      case _ => model

  private def finish(model: Model, gen: Long, ok: Boolean, status: String): Tui[Model, Msg] =
    model.pending match
      case Pending.Running(g) if g == gen =>
        model.pump.stop()
        retail(model.copy(pending = Pending.Idle, status = if ok then "ready" else status)).tui
      case _ => model.tui

  private def append(model: Model, entry: Entry): Model =
    retail(model.copy(entries = model.entries :+ entry))

  private def appendToAssistant(model: Model, delta: String): Model =
    model.entries.lastOption match
      case Some(Entry(Role.Assistant, content)) =>
        retail(model.copy(entries = model.entries.dropRight(1) :+ Entry(Role.Assistant, content + delta)))
      case _ =>
        append(model, Entry(Role.Assistant, delta))

  private def scroll(model: Model, delta: Int): Model =
    val max = PsiTuiView.maxScroll(model)
    val next = math.max(0, math.min(max, model.scrollOffset + delta))
    model.copy(scrollOffset = next, autoTail = next >= max)

  private def retail(model: Model): Model =
    if model.autoTail then model.copy(scrollOffset = PsiTuiView.maxScroll(model)) else model

  private def helpText: String =
    """/help     this list
      |/session  show session path and usage
      |/compact  compress conversation context
      |/new      start a new session
      |/quit     exit
      |Enter while running queues a steer; Escape aborts""".stripMargin
