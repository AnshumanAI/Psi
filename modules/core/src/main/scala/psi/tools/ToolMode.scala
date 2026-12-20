package psi.tools

enum ToolMode(val label: String, val canWrite: Boolean, val canShell: Boolean):
  case ReadOnly  extends ToolMode("read-only", false, false)
  case Workspace extends ToolMode("workspace", true, false)
  case Shell     extends ToolMode("shell", true, true)

object ToolMode:
  val names: String = values.map(_.label).mkString(", ")

  def parse(raw: String): Either[String, ToolMode] =
    values.find(_.label == raw.trim).toRight(s"Unknown tool mode '$raw'. Choose $names.")
