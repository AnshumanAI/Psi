package psi.resources

object Frontmatter:
  final case class Doc(fields: Map[String, String], body: String):
    def get(key: String): Option[String] =
      fields.get(key).map(_.trim).filter(_.nonEmpty)

  def parse(text: String): Doc =
    val t = text.replace("\r\n", "\n")
    if !t.startsWith("---") then Doc(Map.empty, t)
    else
      val rest = t.drop(3).dropWhile(ch => ch == '\n' || ch == '\r')
      val end  = rest.indexOf("\n---")
      if end < 0 then Doc(Map.empty, t)
      else
        val yaml = rest.take(end)
        val body = rest.drop(end + 4).stripPrefix("\n")
        val fields = yaml
          .linesIterator
          .flatMap { line =>
            val idx = line.indexOf(':')
            if idx <= 0 then None
            else
              val key = line.take(idx).trim
              val raw = line.drop(idx + 1).trim.stripPrefix("\"").stripSuffix("\"")
              if key.isEmpty then None else Some(key -> raw)
          }
          .toMap
        Doc(fields, body)
