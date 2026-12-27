package forge

/** A stretch of a text that is not code: a comment, or a string with the mark it began with. `open` says that the text ends
  * before the stretch does, which for a line comment is at the end of its line.
  */
final case class Lexeme(from: Int, to: Int, mark: String, comment: Boolean, open: Boolean)

/** The one reader of comments and strings of the languages that are not for the web. Everything outside its lexemes is code. */
object Lexer:
  private val slash = Set(Language.Swift, Language.Cpp, Language.Java, Language.Kotlin, Language.Scala, Language.Go,
    Language.Rust, Language.CSharp, Language.JavaScript, Language.TypeScript)
  /** Where a comment may hold another one. */
  private val nesting = Set(Language.Swift, Language.Kotlin, Language.Scala, Language.Rust)
  private val character = "'(\\\\u[0-9a-fA-F]{4}|\\\\.|[^\\\\'\n])'".r.pattern
  private val cppRaw = "R\"([^\\s()\\\\]{0,16})\\(".r.pattern

  def read(language: Language, code: String): Vector[Lexeme] =
    val python = language == Language.Python
    val found = Vector.newBuilder[Lexeme]
    var i = 0

    def lineEnd(from: Int): Int = code.indexOf('\n', from) match
      case -1 => code.length
      case at => at
    def put(to: Int, mark: String, comment: Boolean = false, open: Boolean = false): Unit =
      found += Lexeme(i, to, mark, comment, open)
      i = to
    /** A string that ends with `close`, wherever that is, with no escapes. */
    def until(close: String, from: Int, mark: String): Unit = code.indexOf(close, from) match
      case -1 => put(code.length, mark, open = true)
      case at => put(at + close.length, mark)
    def block(): Unit =
      var depth = 1
      var at = i + 2
      while at < code.length && depth > 0 do
        if code.startsWith("*/", at) then
          depth -= 1
          at += 2
        else if nesting(language) && code.startsWith("/*", at) then
          depth += 1
          at += 2
        else at += 1
      put(at, "/*", comment = true, open = depth > 0)
    /** A string that ends in its line. */
    def quoted(quote: Char, from: Int): Unit =
      var at = from
      while at < code.length && code(at) != quote && code(at) != '\n' do at += (if code(at) == '\\' then 2 else 1)
      if at < code.length && code(at) == quote then put(at + 1, quote.toString)
      else put(at.min(code.length), quote.toString, open = true)
    def triple(mark: String): Unit =
      var end = code.indexOf(mark, i + 3)
      if end < 0 then put(code.length, mark, open = true)
      else
        end += 3
        // Quotes right before the closing three belong to the string.
        while end < code.length && code(end) == mark.head do end += 1
        put(end, mark)
    /** `@"…"` of C#: over many lines, a quote is written twice. */
    def verbatim(from: Int): Unit =
      var at = from
      while at < code.length && (code(at) != '"' || code.startsWith("\"\"", at)) do at += (if code(at) == '"' then 2 else 1)
      if at < code.length then put(at + 1, "\"") else put(code.length, "\"", open = true)
    def startsWord = i == 0 || !code(i - 1).isLetterOrDigit && code(i - 1) != '_'
    /** `r#"…"#` of Rust and `R"x(…)x"` of C++. */
    def raw(): Boolean = language match
      case Language.Rust if code(i) == 'r' && (startsWord || code(i - 1) == 'b') =>
        var at = i + 1
        while at < code.length && code(at) == '#' do at += 1
        val there = at < code.length && code(at) == '"'
        if there then until("\"" + "#" * (at - i - 1), at + 1, "\"")
        there
      case Language.Cpp if code(i) == 'R' && startsWord =>
        val matcher = cppRaw.matcher(code).region(i, code.length)
        val there = matcher.lookingAt()
        if there then until(")" + matcher.group(1) + "\"", matcher.end, "\"")
        there
      case _ => false

    while i < code.length do
      val char = code(i)
      if python && char == '#' then put(lineEnd(i), "#", comment = true, open = true)
      else if slash(language) && code.startsWith("//", i) then put(lineEnd(i), "//", comment = true, open = true)
      else if slash(language) && code.startsWith("/*", i) then block()
      else if language == Language.CSharp && (code.startsWith("@\"", i) || code.startsWith("@$\"", i) || code.startsWith("$@\"", i)) then
        verbatim(code.indexOf('"', i) + 1)
      else if (char == 'r' || char == 'R') && raw() then ()
      else if (char == '"' || python && char == '\'') && language != Language.Cpp && language != Language.Go && language != Language.Rust &&
        code.startsWith(char.toString * 3, i) then triple(char.toString * 3)
      else if char == '"' || python && char == '\'' then quoted(char, i + 1)
      else if char == '`' && language == Language.Go then until("`", i + 1, "`")
      else if char == '\'' then
        // A single character; a lone quote is code, such as a lifetime of Rust or a quoted block of Scala.
        val matcher = character.matcher(code).region(i, code.length)
        if matcher.lookingAt() then put(matcher.end, "'") else i += 1
      else i += 1
    found.result()

  /** The text with its comments and strings turned into spaces. Lines and columns stay where they were. */
  def mask(code: String, lexemes: Vector[Lexeme]): String =
    val out = code.toCharArray
    lexemes.foreach(found => (found.from until found.to).foreach(at => if out(at) != '\n' then out(at) = ' '))
    String(out)
