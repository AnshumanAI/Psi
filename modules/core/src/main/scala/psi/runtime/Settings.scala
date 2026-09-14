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
    val global  = read(SessionStore.homeDir.resolve("settings.json"))
    val project = read(cwd.resolve(".psi").resolve("settings.json"))
    merge(merge(Settings(), global), project)

  def read(path: Path): Settings =
    if !Files.isRegularFile(path) then Settings()
    else
      Try {
        val obj = ujson.read(Files.readString(path, StandardCharsets.UTF_8)).obj
        Settings(
          thinking = obj.get("defaultThinkingLevel").flatMap(_.strOpt).flatMap(ThinkingLevel.fromString).getOrElse(ThinkingLevel.Off),
          steeringMode = obj.get("steeringMode").flatMap(_.strOpt).map(QueueMode.fromString).getOrElse(QueueMode.OneAtATime),
          followUpMode = obj.get("followUpMode").flatMap(_.strOpt).map(QueueMode.fromString).getOrElse(QueueMode.OneAtATime)
        )
      }.getOrElse(Settings())

  def merge(base: Settings, overlay: Settings): Settings =
    Settings(
      thinking = if overlay.thinking != ThinkingLevel.Off || base.thinking == ThinkingLevel.Off then overlay.thinking else base.thinking,
      steeringMode = overlay.steeringMode,
      followUpMode = overlay.followUpMode
    )
