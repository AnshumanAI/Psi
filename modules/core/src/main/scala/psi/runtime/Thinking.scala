package psi.runtime

import org.llm4s.llmconnect.model.ReasoningEffort

enum ThinkingLevel:
  case Off, Minimal, Low, Medium, High, XHigh, Max

  def label: String = this match
    case Off     => "off"
    case Minimal => "minimal"
    case Low     => "low"
    case Medium  => "medium"
    case High    => "high"
    case XHigh   => "xhigh"
    case Max     => "max"

  def toEffort: ReasoningEffort = this match
    case Off | Minimal => ReasoningEffort.None
    case Low           => ReasoningEffort.Low
    case Medium        => ReasoningEffort.Medium
    case High | XHigh | Max => ReasoningEffort.High

  def next: ThinkingLevel =
    val all = ThinkingLevel.values
    all((ordinal + 1) % all.length)

object ThinkingLevel:
  def fromString(raw: String): Option[ThinkingLevel] =
    raw.trim.toLowerCase match
      case "off" | "none" => Some(Off)
      case "minimal"      => Some(Minimal)
      case "low"          => Some(Low)
      case "medium"       => Some(Medium)
      case "high"         => Some(High)
      case "xhigh"        => Some(XHigh)
      case "max"          => Some(Max)
      case _              => None
