package psi.runtime

import psi.session.SessionStore

import java.nio.charset.StandardCharsets
import java.nio.file.{ Files, Path }
import scala.util.Try

final case class Settings(
  thinking: ThinkingLevel = ThinkingLevel.Off,
  steeringMode: QueueMode = QueueMode.OneAtATime,
  followUpMode: QueueMode = QueueMode.OneAtATime
)

object Settings:
  def load(cwd: Path): Settings =
    load(cwd, SessionStore.homeDir.resolve("settings.json"))

  private[psi] def load(cwd: Path, globalPath: Path): Settings =
    val global  = readLayer(globalPath)
    val project = readLayer(cwd.resolve(".psi").resolve("settings.json"))
    merge(merge(Settings(), global), project)

  def read(path: Path): Settings =
    merge(Settings(), readLayer(path))

  /** `None` means the field is absent from this file and must inherit from the prior layer. */
  private final case class Layer(
    thinking: Option[ThinkingLevel] = None,
    steeringMode: Option[QueueMode] = None,
    followUpMode: Option[QueueMode] = None
  )

  private def readLayer(path: Path): Layer =
    if !Files.isRegularFile(path) then Layer()
    else
      Try {
        val obj = ujson.read(Files.readString(path, StandardCharsets.UTF_8)).obj
        Layer(
          thinking = obj.get("defaultThinkingLevel").flatMap(_.strOpt).flatMap(ThinkingLevel.fromString),
          steeringMode = obj.get("steeringMode").flatMap(_.strOpt).map(QueueMode.fromString),
          followUpMode = obj.get("followUpMode").flatMap(_.strOpt).map(QueueMode.fromString)
        )
      }.getOrElse(Layer())

  def merge(base: Settings, overlay: Settings): Settings =
    Settings(
      thinking = overlay.thinking,
      steeringMode = overlay.steeringMode,
      followUpMode = overlay.followUpMode
    )

  private def merge(base: Settings, layer: Layer): Settings =
    Settings(
      thinking = layer.thinking.getOrElse(base.thinking),
      steeringMode = layer.steeringMode.getOrElse(base.steeringMode),
      followUpMode = layer.followUpMode.getOrElse(base.followUpMode)
    )
