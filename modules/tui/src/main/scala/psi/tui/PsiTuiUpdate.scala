package psi.tui

import org.llm4s.agent.streaming.AgentEvent
import psi.resources.ProjectMemory
import psi.tui.PsiTuiModel.{Model, Msg}
import termflow.tui.*
import termflow.tui.Tui.*
import termflow.tui.TuiPrelude.*

import scala.concurrent.{ExecutionContext, Future}

object PsiTuiUpdate:
  private val sessionChanges  = Set("/compact", "/new", "/tree", "/fork", "/clone", "/name", "/resume", "/model")
  private val builtInCommands = sessionChanges ++ Set("/session", "/thinking", "/memory")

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
      case Msg.PumpTick(gen) =>
        pump(model, gen, ctx).tui
      case Msg.RunComplete(gen) =>
        finish(model, gen, None).tui
      case Msg.RunFailed(gen, message) =>
        finish(model, gen, Some(message)).tui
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
      case KeyDecoder.InputKey.Ctrl('C') =>
        model.session.abort()
        Tui(model, Cmd.Exit)
      case KeyDecoder.InputKey.Escape =>
        model.pending match
          case Pending.Idle => model.tui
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
      case s if builtInCommands.contains(commandName(s)) || s.startsWith("/skill:") =>
        Right(Msg.Submit(s))
      case s if s.startsWith("/") && !s.startsWith("//") =>
        val name = commandName(s).drop(1)
        if psi.runtime.Expand.load(model.session.cwd).template(name).isDefined then Right(Msg.Submit(s))
        else Left(TermFlowError.CommandError(s"unknown command: /$name"))
      case other => Right(Msg.Submit(other))

  private def commandName(text: String): String = text.takeWhile(!_.isWhitespace)

  private def submit(model: Model, text: String, ctx: RuntimeCtx[Msg])(using ExecutionContext): Tui[Model, Msg] =
    val command     = commandName(text)
    val arg         = text.drop(command.length).trim
    val optionalArg = Option.when(arg.nonEmpty)(arg)
    command match
      case cmd if sessionChanges.contains(cmd) && model.pending != Pending.Idle =>
        model.copy(status = s"Wait for the turn to finish before using $cmd").tui
      case "/session" =>
        val snap  = model.session.snapshot
        val label = snap.session.flatMap(_.header.name).getOrElse("Unnamed session")
        val file  = snap.session.map(_.path.toString).getOrElse("Not saved (--no-session)")
        append(
          model,
          Entry(Role.Status, s"$label\n$file\n${snap.usageLine} · tools: ${model.session.toolMode.label}")
        ).tui
      case "/memory" =>
        val heading = s"${ProjectMemory.RelativePath} (loaded into new conversations)"
        val body = ProjectMemory.read(model.session.cwd) match
          case Right(Some(notes)) => s"$heading\n\n$notes"
          case Right(None)        => s"No project notes. Create $heading."
          case Left(err)          => err.formatted
        append(model, Entry(Role.Status, body)).tui
      case "/compact" =>
        model.session.compact(optionalArg) match
          case Left(err) => model.copy(status = err.formatted).tui
          case Right(_)  => append(model.copy(status = "compacted"), Entry(Role.Status, "conversation compacted")).tui
      case "/tree" =>
        if arg.isEmpty then append(model, Entry(Role.Status, model.session.treeText)).tui
        else
          model.session.setLeaf(arg) match
            case Left(err) => model.copy(status = err.formatted).tui
            case Right(_)  => showSession(model, s"Switched to branch $arg").tui
      case "/fork" =>
        model.session.fork(optionalArg, None) match
          case Left(err) => model.copy(status = err.formatted).tui
          case Right(_)  => showSession(model, "Forked into a new session").tui
      case "/clone" =>
        model.session.cloneBranch(None) match
          case Left(err) => model.copy(status = err.formatted).tui
          case Right(_)  => showSession(model, "Cloned active branch").tui
      case "/name" =>
        model.session.rename(arg) match
          case Left(err) => model.copy(status = err.formatted).tui
          case Right(_)  => append(model, Entry(Role.Status, s"Session named $arg")).tui
      case "/thinking" =>
        if arg.isEmpty then model.copy(status = s"Thinking ${model.session.cycleThinking.label}").tui
        else
          psi.runtime.ThinkingLevel.fromString(arg) match
            case Some(level) =>
              model.session.setThinking(level)
              model.copy(status = s"Thinking ${level.label}").tui
            case None => model.copy(status = s"Unknown thinking level: $arg").tui
      case "/model" =>
        if arg.isEmpty then
          val names = psi.runtime.ProviderSelect.Names.mkString(", ")
          append(
            model,
            Entry(Role.Status, s"provider ${model.session.providerName} model ${model.session.modelName}\n$names")
          ).tui
        else
          model.session.setModel(arg) match
            case Left(err) => model.copy(status = err.formatted).tui
            case Right(_) =>
              append(
                model.copy(status = s"model ${model.session.modelName}"),
                Entry(Role.Status, s"provider ${model.session.providerName} model ${model.session.modelName}")
              ).tui
      case "/resume" =>
        if arg.isEmpty then browseSessions(model).tui
        else
          model.session.resume(arg) match
            case Left(err) => model.copy(status = err.formatted).tui
            case Right(_)  => showSession(model, "Resumed session").tui
      case "/new" =>
        model.session.newSession(optionalArg) match
          case Left(err) => model.copy(status = err.formatted).tui
          case Right(_)  => showSession(model, "New session").tui
      case _ =>
        model.pending match
          case Pending.Running(_) =>
            model.session.steer(text) match
              case Left(err) => model.copy(status = err.formatted).tui
              case Right(_) =>
                append(model, Entry(Role.Status, s"queued steer: $text")).copy(status = "steer queued").tui
          case Pending.Idle =>
            startTurn(model, text, ctx)

  private def browseSessions(model: Model): Model =
    model.session.listSessions match
      case Left(err) => model.copy(status = err.formatted)
      case Right(sessions) =>
        val current = model.session.session.map(_.header.id)
        val saved = sessions.filter(s => s.header.name.nonEmpty || s.entries.nonEmpty || current.contains(s.header.id))
        val body =
          if saved.isEmpty then "No saved sessions in this workspace."
          else
            saved
              .map { s =>
                val mark = if current.contains(s.header.id) then "  (active)" else ""
                s"${s.header.id}  ${s.header.name.getOrElse("Unnamed session")}$mark"
              }
              .mkString("To open a saved session, use /resume <id>.\n", "\n", "")
        append(model, Entry(Role.Status, body))

  private def showSession(model: Model, status: String): Model =
    val history = model.session.session.toVector.flatMap(Entry.saved)
    retail(model.copy(entries = history :+ Entry(Role.Status, status), status = status, autoTail = true))

  private def startTurn(model: Model, prompt: String, ctx: RuntimeCtx[Msg])(using ExecutionContext): Tui[Model, Msg] =
    val gen  = model.generation + 1
    val pump = new EventPump
    val next = append(model.copy(autoTail = true), Entry(Role.User, prompt)).copy(
      pending = Pending.Running(gen),
      generation = gen,
      pump = pump,
      status = "running…"
    )
    val task: AsyncResult[Option[String]] = Future {
      val outcome = next.session.prompt(prompt, ev => if pump.offer(ev) then ctx.publish(Cmd.GCmd(Msg.PumpTick(gen))))
      Right(outcome.left.toOption.map(_.formatted))
    }
    val cmd = Cmd.asyncResult[Option[String], Msg](
      task = task,
      onSuccess = {
        case None        => Msg.RunComplete(gen)
        case Some(error) => Msg.RunFailed(gen, error)
      },
      onError = err => Msg.RunFailed(gen, err.toString)
    )
    Tui(next, cmd)

  private def pump(model: Model, gen: Long, ctx: RuntimeCtx[Msg]): Model =
    model.pending match
      case Pending.Running(active) if active == gen =>
        val (events, more) = model.pump.drain()
        if more then ctx.publish(Cmd.GCmd(Msg.PumpTick(gen)))
        retail(events.foldLeft(model)(applyEvent))
      case _ => model

  private def applyEvent(model: Model, ev: AgentEvent): Model =
    ev match
      case AgentEvent.TextDelta(delta, _) =>
        appendToAssistant(model, delta)
      case AgentEvent.ToolCallStarted(_, name, args, _) =>
        model.copy(entries = model.entries :+ Entry(Role.Tool, s"$name ${args.toString.take(180)}"))
      case AgentEvent.ToolCallCompleted(_, name, result, success, _, _) =>
        val flag = if success then "ok" else "err"
        model.copy(entries = model.entries :+ Entry(Role.Tool, s"$name $flag ${result.take(240)}"))
      case _ => model

  private[tui] def finish(model: Model, gen: Long, error: Option[String]): Model =
    model.pending match
      case Pending.Running(g) if g == gen =>
        val drained = model.pump.closeAndDrain().foldLeft(model)(applyEvent)
        val status  = error.fold("ready")(_ => "Turn failed")
        val entries = drained.entries ++ error.map(msg => Entry(Role.Status, msg))
        retail(drained.copy(entries = entries, pending = Pending.Idle, status = status))
      case _ => model

  private def append(model: Model, entry: Entry): Model =
    retail(model.copy(entries = model.entries :+ entry))

  private def appendToAssistant(model: Model, delta: String): Model =
    model.entries.lastOption match
      case Some(Entry(Role.Assistant, content)) =>
        model.copy(entries = model.entries.updated(model.entries.size - 1, Entry(Role.Assistant, content + delta)))
      case _ =>
        model.copy(entries = model.entries :+ Entry(Role.Assistant, delta))

  private def scroll(model: Model, delta: Int): Model =
    val max  = PsiTuiView.maxScroll(model)
    val next = math.max(0, math.min(max, model.scrollOffset + delta))
    model.copy(scrollOffset = next, autoTail = next >= max)

  private def retail(model: Model): Model =
    if model.autoTail then model.copy(scrollOffset = PsiTuiView.maxScroll(model)) else model

  private def helpText: String =
    """/help     this list
      |/session  show session path and usage
      |/memory   view project notes for new conversations
      |/resume [id]  list or open sessions for this directory
      |/tree [id]  show tree or jump to an entry
      |/fork [id]  fork into a new session file
      |/clone    duplicate the active branch
      |/name <n> set session display name
      |/thinking [level]  show/cycle/set thinking
      |/model [name]  list or switch provider
      |/compact [focus]  compress conversation context
      |/new [name]  start a new session
      |/skill:name [args]  load a skill
      |!cmd      run a command and send output to the model (requires --tools shell)
      |/quit     exit
      |Enter while running queues a steer; Escape aborts""".stripMargin
