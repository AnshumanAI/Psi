package psi.tui

import psi.tui.PsiTuiModel.Model
import termflow.tui.*
import termflow.tui.TuiPrelude.*
import termflow.tui.widgets

object PsiTuiView:
  def transcriptWidth(model: Model): Int  = math.max(8, math.max(model.width, 40) - 2)
  def transcriptHeight(model: Model): Int = math.max(3, math.max(model.height, 12) - 5)
  def transcriptOrigin(model: Model): Coord = Coord(2.x, 4.y)

  def maxScroll(model: Model): Int =
    widgets.LogView.maxScroll(transcriptLines(model), transcriptWidth(model), transcriptHeight(model), wrap = true)

  def transcriptLines(model: Model): Vector[String] =
    if model.entries.isEmpty then Vector("(type a request, or /help)")
    else
      model.entries.flatMap { e =>
        Vector(s"${e.role.label}: ${e.content}", "")
      }.dropRight(1)

  def view(model: Model): RootNode =
    given Theme = Theme.dark
    val width  = math.max(model.width, 40)
    val height = math.max(model.height, 12)
    val running = model.pending match
      case Pending.Running(_) => " · running"
      case Pending.Idle       => ""
    val title = s"psi — ${model.session.modelName} · ${model.session.thinking.label}$running"
    val help  = "Enter send · /help · Ctrl+C quit"
    val snap  = model.session.snapshot
    val footerRight = snap.usageLine

    val transcript = widgets.LogView(
      lines = transcriptLines(model),
      width = transcriptWidth(model),
      height = transcriptHeight(model),
      scrollOffset = model.scrollOffset,
      at = transcriptOrigin(model),
      wrap = true
    )
    val statusBar = widgets.StatusBar(
      left = s" ${snap.cwd.getFileName} ",
      center = model.status,
      right = s" $footerRight ",
      width = width,
      at = Coord(1.x, (height - 1).y)
    )
    val rendered = PromptHistory.renderWithPrefix(model.prompt, "> ")
    val titleNode = TextNode(1.x, 1.y, List(Text(pad(title, width), Style(fg = summon[Theme].primary, bold = true))))
    val helpNode  = TextNode(1.x, 2.y, List(Text(pad(help, width), Style(fg = summon[Theme].secondary))))

    RootNode(
      width = width,
      height = height,
      children = List(titleNode, helpNode) ++ transcript ++ List(statusBar),
      input = Some(
        InputNode(
          1.x,
          height.y,
          rendered.text,
          Style(fg = summon[Theme].success),
          cursor = rendered.cursorIndex,
          lineWidth = math.max(1, width - 1),
          prefixLength = rendered.prefixLength
        )
      )
    )

  private def pad(s: String, width: Int): String =
    val w = math.max(0, width)
    if s.length >= w then s.take(w) else s + " " * (w - s.length)
