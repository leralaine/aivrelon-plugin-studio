package forge

/** A command line written by a person, as the words that a program gets. No shell takes part. */
object CommandLine:
  def arguments(line: String): Seq[String] =
    val result = Vector.newBuilder[String]
    val word = StringBuilder()
    var quote = 0.toChar
    var escaped = false
    var active = false
    def finish(): Unit =
      if active then result += word.toString
      word.clear()
      active = false
    line.foreach { c =>
      if escaped then
        word += c
        escaped = false
      else if c == 92 && quote != 39 && !PlatformTools.windows then escaped = true
      else if quote != 0 then
        if c == quote then quote = 0.toChar else word += c
      else if c == 34 || c == 39 then quote = c
      else if c.isWhitespace then finish()
      else word += c
      if !c.isWhitespace || word.nonEmpty then active = true
    }
    require(!escaped && quote == 0, "Close the quote or escape in the command")
    finish()
    val args = result.result()
    require(args.headOption.exists(_.nonEmpty), "Enter a launch command")
    args
