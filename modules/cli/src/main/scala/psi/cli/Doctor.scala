package psi.cli

import psi.PsiVersion
import psi.runtime.ProviderSelect
import psi.session.SessionStore

import java.nio.file.{Files, Path}

private[cli] object Doctor:
  final case class Report(lines: Vector[String], ready: Boolean)

  def inspect(cwd: Path, options: Options, env: Map[String, String]): Report =
    val workspaceReady = Files.isDirectory(cwd) && Files.isReadable(cwd)
    val provider = ProviderSelect.name(env, options.provider) match
      case Right(name) =>
        val missing = ProviderSelect.missingInputs(name, env)
        if missing.isEmpty then (s"$name (environment check passed)", true)
        else (s"$name (missing ${missing.mkString(" and ")})", false)
      case Left(_) =>
        (s"unavailable; set a provider API key or choose --provider (${ProviderSelect.Names.mkString(", ")})", false)

    val shellWarning = Option.when(options.toolMode.canShell)(
      "Warning: shell commands run as your user, outside any sandbox, with the inherited environment."
    )
    Report(
      Vector(
        s"Psi ${PsiVersion.value} - offline setup check",
        s"Java: ${Runtime.version()}",
        s"Workspace: $cwd${if workspaceReady then "" else " (not readable)"}",
        s"Sessions: ${SessionStore.dirFor(cwd)}",
        s"Tool access: ${options.toolMode.label}",
        s"Code search: ${options.searchBackend.label}",
        s"Provider: ${provider._1}",
        "No network, authentication, or model availability checks were performed."
      ) ++ shellWarning,
      ready = workspaceReady && provider._2
    )
