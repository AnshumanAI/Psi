package psi.runtime

object ProviderSelect:
  val Name: String = "openrouter-main"

  def name(env: Map[String, String]): Either[String, String] =
    val key = env.get("OPENROUTER_API_KEY").map(_.trim).filter(_.nonEmpty)
    if key.isDefined then Right(Name)
    else Left("Set OPENROUTER_API_KEY")
