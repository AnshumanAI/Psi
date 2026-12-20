package psi.runtime

import com.typesafe.config.ConfigFactory
import org.scalatest.funsuite.AnyFunSuite

class ProviderRuntimeSpec extends AnyFunSuite:
  private val config = ConfigFactory
    .parseString(
      """llm4s.providers {
      |  provider = unrelated
      |  unrelated {
      |    provider = mistral
      |    model = "mistral-large-latest"
      |  }
      |  ollama-local {
      |    provider = ollama
      |    model = "llama3.2"
      |    baseUrl = "http://127.0.0.1:11434"
      |  }
      |}""".stripMargin
    )
    .withFallback(ConfigFactory.defaultReference())
    .resolve()

  test("selected provider loads even if unrelated profiles lack required settings") {
    val provider = ProviderRuntime.load("ollama-local", config).fold(err => fail(err.formatted), identity)
    assert(provider.model == "llama3.2")
  }

  test("missing settings for the selected provider are reported") {
    assert(ProviderRuntime.load("unrelated", config).left.toOption.exists(_.formatted.contains("apiKey")))
    assert(ProviderRuntime.load("unknown", config).left.toOption.exists(_.formatted.contains("No configuration")))
  }
