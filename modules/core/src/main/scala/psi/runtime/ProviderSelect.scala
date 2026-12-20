package psi.runtime

/** Choose a named Psi provider: invocation override, environment override, then auto-detection. */
object ProviderSelect:
  final case class Entry(
      name: String,
      keyEnvs: Seq[String] = Seq.empty,
      extraEnvs: Seq[String] = Seq.empty
  )

  val Catalog: Seq[Entry] = Seq(
    Entry("openrouter-main", Seq("OPENROUTER_API_KEY")),
    Entry("anthropic-main", Seq("ANTHROPIC_API_KEY")),
    Entry("openai-main", Seq("OPENAI_API_KEY")),
    Entry("gemini-main", Seq("GOOGLE_API_KEY", "GEMINI_API_KEY")),
    Entry("azure-main", Seq("AZURE_API_KEY"), Seq("AZURE_API_BASE", "AZURE_ENDPOINT")),
    Entry("deepseek-main", Seq("DEEPSEEK_API_KEY")),
    Entry("mistral-main", Seq("MISTRAL_API_KEY")),
    Entry("cohere-main", Seq("COHERE_API_KEY")),
    Entry("zai-main", Seq("ZAI_API_KEY")),
    Entry("ollama-local", extraEnvs = Seq("OLLAMA_BASE_URL", "OLLAMA_MODEL"))
  )

  val Names: Seq[String] = Catalog.map(_.name)

  def missingInputs(provider: String, env: Map[String, String]): Seq[String] =
    Catalog.find(_.name == provider).toSeq.flatMap { entry =>
      val required = if entry.name == "ollama-local" then Seq.empty else Seq(entry.keyEnvs, entry.extraEnvs)
      required.filter(group => group.nonEmpty && !group.exists(value(env, _).isDefined)).map(_.mkString(" or "))
    }

  private def value(env: Map[String, String], key: String): Option[String] =
    env.get(key).map(_.trim).filter(_.nonEmpty)

  def name(env: Map[String, String], overrideName: Option[String] = None): Either[String, String] =
    def present(entry: Entry): Boolean =
      if entry.name == "ollama-local" then entry.extraEnvs.exists(value(env, _).isDefined)
      else missingInputs(entry.name, env).isEmpty

    overrideName.map(_.trim).orElse(value(env, "PSI_PROVIDER")).orElse(value(env, "LLM4S_PROVIDER")) match
      case Some(requested) if Names.contains(requested) => Right(requested)
      case Some(requested) =>
        Left(s"Unknown provider '$requested'. Known: ${Names.mkString(", ")}")
      case None =>
        Catalog
          .find(present)
          .map(_.name)
          .toRight(
            s"Set PSI_PROVIDER (${Names.mkString(", ")}) or an API key (OPENROUTER_API_KEY, ANTHROPIC_API_KEY, OPENAI_API_KEY, ...)"
          )
