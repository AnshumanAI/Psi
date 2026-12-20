package psi.runtime

import org.scalatest.funsuite.AnyFunSuite

class ProviderSelectSpec extends AnyFunSuite:

  test("OpenRouter key is used when no provider name is set") {
    assert(ProviderSelect.name(Map("OPENROUTER_API_KEY" -> "sk-or-test")) == Right("openrouter-main"))
  }

  test("Anthropic key is used when no provider name is set") {
    assert(ProviderSelect.name(Map("ANTHROPIC_API_KEY" -> "sk-ant-test")) == Right("anthropic-main"))
  }

  test("OpenAI key is used when no provider name is set") {
    assert(ProviderSelect.name(Map("OPENAI_API_KEY" -> "sk-test")) == Right("openai-main"))
  }

  test("PSI_PROVIDER wins over other keys") {
    val env = Map(
      "PSI_PROVIDER"       -> "anthropic-main",
      "OPENROUTER_API_KEY" -> "sk-or-test",
      "ANTHROPIC_API_KEY"  -> "sk-ant-test"
    )
    assert(ProviderSelect.name(env) == Right("anthropic-main"))
  }

  test("unknown PSI_PROVIDER is rejected") {
    assert(ProviderSelect.name(Map("PSI_PROVIDER" -> "nope")).isLeft)
  }

  test("empty env fails closed") {
    assert(ProviderSelect.name(Map.empty).isLeft)
  }

  test("explicit provider overrides the environment and supports local defaults") {
    val env = Map("PSI_PROVIDER" -> "openai-main", "LLM4S_PROVIDER" -> "anthropic-main")
    assert(ProviderSelect.name(env, Some("ollama-local")) == Right("ollama-local"))
    assert(ProviderSelect.name(env, Some("unknown")).isLeft)
    assert(ProviderSelect.missingInputs("ollama-local", Map.empty).isEmpty)
  }

  test("provider diagnostics recognize alternate credential names and Azure endpoint requirements") {
    assert(ProviderSelect.missingInputs("gemini-main", Map("GOOGLE_API_KEY" -> "configured")).isEmpty)
    assert(
      ProviderSelect.missingInputs("azure-main", Map("AZURE_API_KEY" -> "configured")) ==
        Seq("AZURE_API_BASE or AZURE_ENDPOINT")
    )
  }
