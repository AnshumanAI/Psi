package psi.runtime

import com.typesafe.config.{Config, ConfigFactory, ConfigUtil}
import org.llm4s.config.Llm4sConfig
import org.llm4s.config.ProvidersConfigModel.*
import org.llm4s.llmconnect.config.ProviderConfig
import psi.PsiError

import scala.util.Try

private[runtime] object ProviderRuntime:
  def load(name: String, config: => Config = ConfigFactory.load()): PsiError.Result[ProviderConfig] =
    val selected = ConfigUtil.joinPath("llm4s", "providers", name)
    Try {
      val base = config
      if !base.hasPath(selected) then Left(PsiError.Config(s"No configuration for provider '$name'"))
      else
        val section = base.getConfig(selected)
        def value(field: String): Option[String] =
          Option.when(section.hasPath(field))(section.getString(field)).map(_.trim).filter(_.nonEmpty)

        for
          kind <- value("provider")
            .flatMap(ProviderKind.fromString)
            .toRight(PsiError.Config(s"Provider '$name' is missing a valid provider type"))
          model <- value("model").map(ModelName.apply).toRight(PsiError.Config(s"Provider '$name' is missing a model"))
          // The name-based API validates the full catalog. Give llm4s only the chosen profile to resolve.
          key = ProviderName(name)
          entry = NamedProviderConfig(
            provider = kind,
            model = model,
            baseUrl = value("baseUrl").map(BaseUrl.apply),
            apiKey = value("apiKey").map(ApiKey.apply),
            organization = value("organization"),
            endpoint = value("endpoint"),
            apiVersion = value("apiVersion")
          )
          (errors, resolved) = Llm4sConfig.providerConfigs(Map(key -> entry))
          provider <- resolved
            .get(key)
            .toRight(
              PsiError.Config(errors.get(key).map(_.formatted).getOrElse(s"Provider '$name' could not be resolved"))
            )
        yield provider
    }.toEither.left.map(ex => PsiError.fromThrowable("could not load provider configuration", ex)).flatten
