package psi

import org.llm4s.error.LLMError

enum PsiError:
  case Config(message: String)
  case Session(message: String)
  case Tool(message: String)
  case Protocol(message: String)
  case Llm(error: LLMError)
  case Io(message: String, cause: Option[Throwable] = None)
  case Cancelled(message: String = "cancelled")

  def formatted: String = this match
    case Config(message)        => s"config: $message"
    case Session(message)       => s"session: $message"
    case Tool(message)          => s"tool: $message"
    case Protocol(message)      => s"protocol: $message"
    case Llm(error)             => error.formatted
    case Io(message, Some(ex))  => s"io: $message (${ex.getMessage})"
    case Io(message, None)      => s"io: $message"
    case Cancelled(message)     => message

object PsiError:
  type Result[+A] = Either[PsiError, A]

  def fromThrowable(message: String, cause: Throwable): PsiError =
    Io(message, Some(cause))
