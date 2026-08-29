package psi.runtime

import org.scalatest.funsuite.AnyFunSuite

class ProviderSelectSpec extends AnyFunSuite:

  test("OpenRouter key is required") {
    assert(ProviderSelect.name(Map("OPENROUTER_API_KEY" -> "sk-or-test")) == Right("openrouter-main"))
    assert(ProviderSelect.name(Map.empty).isLeft)
  }
