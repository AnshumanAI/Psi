package psi.tui

import psi.runtime.AgentSession
import psi.tui.PsiTuiModel.{Model, Msg}
import termflow.tui.*
import termflow.tui.Tui.*
import termflow.tui.TuiPrelude.*

import scala.concurrent.ExecutionContext

final class PsiTuiApp(session: AgentSession)(using ExecutionContext) extends TuiApp[Model, Msg]:
  override def init(ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
    Sub.InputKey(Msg.ConsoleInputKey.apply, Msg.ConsoleInputError.apply, ctx)
    Sub.TerminalResize(250L, Msg.Resize.apply, ctx)
    val entries = session.session.toVector.flatMap(Entry.saved)
    val initial = Model(
      width = ctx.terminal.width,
      height = ctx.terminal.height,
      session = session,
      entries = entries,
      scrollOffset = 0,
      autoTail = true,
      prompt = PromptHistory.initial(InMemoryHistoryStore(maxEntries = 200)),
      pending = Pending.Idle,
      status = "ready",
      generation = 0L,
      pump = new EventPump
    )
    initial.copy(scrollOffset = PsiTuiView.maxScroll(initial)).tui

  override def update(model: Model, msg: Msg, ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
    PsiTuiUpdate(model, msg, ctx)

  override def view(model: Model): RootNode = PsiTuiView.view(model)

  override def toMsg(input: PromptLine): Result[Msg] =
    input.value.trim match
      case ""                => Right(Msg.NoOp)
      case "/quit" | "/exit" => Right(Msg.Quit)
      case "/help"           => Right(Msg.AppendHelp)
      case other             => Right(Msg.Submit(other))

object PsiTuiApp:
  def run(session: AgentSession): Unit =
    given ExecutionContext = ExecutionContext.global
    TuiRuntime.run(new PsiTuiApp(session))
