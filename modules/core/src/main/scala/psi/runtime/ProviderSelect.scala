package psi.runtime

/** Choose a named Psi provider. Explicit PSI_PROVIDER wins; otherwise first matching API key. */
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

  def name(env: Map[String, String]): Either[String, String] =
    def get(key: String): Option[String] =
      env.get(key).map(_.trim).filter(_.nonEmpty)

    def present(entry: Entry): Boolean =
      val hasKey   = entry.keyEnvs.exists(get(_).isDefined)
      val hasExtra = entry.extraEnvs.exists(get(_).isDefined)
      if entry.name == "ollama-local" then hasExtra
      else if entry.name == "azure-main" then hasKey && hasExtra
      else hasKey

    get("PSI_PROVIDER").orElse(get("LLM4S_PROVIDER")) match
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
