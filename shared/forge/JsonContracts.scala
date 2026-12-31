package forge

/** Extracts JSON objects from CLI text without evaluating or executing any content. */
object JsonContracts:
  def lastObject(raw: String): Either[String, String] =
    if raw == null || raw.trim.isEmpty then return Left("Expected one JSON object")
    val objects = Vector.newBuilder[String]
    var depth = 0
    var start = -1
    var inString = false
    var escaped = false
    var index = 0
    while index < raw.length do
      val char = raw.charAt(index)
      if inString then
        if escaped then escaped = false
        else if char == '\\' then escaped = true
        else if char == '"' then inString = false
      else
        char match
          case '"' if depth > 0 => inString = true
          case '{'              =>
            if depth == 0 then start = index
            depth += 1
          case '}' if depth > 0 =>
            depth -= 1
            if depth == 0 then objects += raw.substring(start, index + 1)
          case _ => ()
      index += 1
    val completed = objects.result()
    if completed.isEmpty then Left("Expected one JSON object") else Right(completed.last)
