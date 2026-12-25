package forge

/** What aivrelon knows about the text of C# files by itself, without the .NET SDK. */
object CSharp:
  /** Comments and strings with their places. Code inside of `$"{here}"` stays code. */
  def pieces(code: String): Vector[(Int, Int, Boolean)] =
    val found = Vector.newBuilder[(Int, Int, Boolean)]
    def lineEnd(from: Int): Int = code.indexOf('\n', from) match { case -1 => code.length; case at => at }
    def count(char: Char, from: Int): Int = code.iterator.drop(from).takeWhile(_ == char).size
    /** Reads code until its end, or until the bracket that closes a hole of a string. */
    def read(from: Int, hole: Int): Int =
      var i = from
      var depth = 0
      while i < code.length do
        val char = code(i)
        if code.startsWith("//", i) then
          val end = lineEnd(i)
          found += ((i, end, true))
          i = end
        else if code.startsWith("/*", i) then
          val end = code.indexOf("*/", i + 2) match { case -1 => code.length; case at => at + 2 }
          found += ((i, end, true))
          i = end
        else if char == '\'' then
          var end = i + 1
          while end < code.length && code(end) != '\'' && code(end) != '\n' do end += (if code(end) == '\\' then 2 else 1)
          end = (end + 1).min(code.length)
          found += ((i, end, false))
          i = end
        else if char == '"' || (char == '$' || char == '@') && code.drop(i).take(12).dropWhile(mark => mark == '$' || mark == '@').startsWith("\"") then i = string(i)
        else if hole > 0 && char == '{' then { depth += 1; i += 1 }
        else if hole > 0 && char == '}' then
          if depth == 0 then return i
          depth -= 1
          i += 1
        else i += 1
      i
    def string(from: Int): Int =
      var i = from
      while code(i) != '"' do i += 1
      val marks = code.substring(from, i)
      val holes = marks.count(_ == '$')
      val quotes = count('"', i)
      val raw = quotes >= 3
      val verbatim = marks.contains('@')
      var start = from
      if !raw && quotes == 2 && !verbatim then
        found += ((from, i + 2, false))
        return i + 2
      i += (if raw then quotes else 1)
      while i < code.length do
        val char = code(i)
        if char == '"' && raw && count('"', i) >= quotes then
          i += count('"', i)
          found += ((start, i, false))
          return i
        else if char == '"' && !raw && verbatim && i + 1 < code.length && code(i + 1) == '"' then i += 2
        else if char == '"' && !raw || char == '\n' && !raw && !verbatim then
          i += (if char == '"' then 1 else 0)
          found += ((start, i, false))
          return i
        else if char == '\\' && !raw && !verbatim then i += 2
        else if char == '{' && holes > 0 then
          val open = count('{', i)
          val width = if raw then holes else 1
          // Two brackets are one written bracket, except in raw strings, which say with $ how many open a hole.
          if raw && open >= width || !raw && open % 2 == 1 then
            i += open
            found += ((start, i, false))
            i = read(i, width)
            start = i
            i += width
          else i += open
        else i += 1
      found += ((start, code.length, false))
      code.length
    read(0, 0)
    found.result().map((from, until, comment) => (from, until.min(code.length), comment)).filter((from, until, _) => until > from)

  def mask(code: String): String =
    val out = code.toCharArray
    pieces(code).foreach((from, until, _) => (from until until).foreach(i => if out(i) != '\n' then out(i) = ' '))
    String(out)

  private val words = ("abstract as async await base bool break byte case catch char checked class const continue decimal default delegate do double else enum event explicit extern false finally fixed float for foreach get global goto if " +
    "implicit in init int interface internal is lock long nameof namespace new not null object operator or and out override params partial private protected public readonly record ref required return sbyte scoped sealed set short sizeof stackalloc " +
    "static string struct switch this throw true try typeof uint ulong unchecked unsafe ushort using var virtual void volatile when where while with yield nint nuint file add remove").split(' ')
  private val rules = Vector("(?m)^[ \\t]*#[ \\t]*\\w+" -> "keyword", ("(?<![.@\\w])(?:" + words.mkString("|") + ")\\b") -> "keyword", "\\b(?:0[xXbB][\\da-fA-F_]+|\\d[\\d_]*(?:\\.\\d[\\d_]*)?(?:[eE][+-]?\\d+)?)[fFdDmMuUlL]*\\b" -> "number",
    "\\b[A-Za-z_]\\w*(?=\\s*(?:<[\\w\\s,.<>?\\[\\]]*>)?\\()" -> "call", "\\b[A-Z]\\w*\\b" -> "type-name").map((text, style) => java.util.regex.Pattern.compile(text) -> style)
  /** A style for every character, null where there is none. */
  def styles(code: String): Array[String] =
    val result = Array.fill[String](code.length)(null)
    val masked = mask(code)
    pieces(code).foreach((from, until, comment) => (from until until).foreach(result(_) = if comment then "comment" else "string"))
    rules.foreach { (pattern, style) =>
      val matcher = pattern.matcher(masked)
      while matcher.find() do (matcher.start() until matcher.end()).foreach(i => if result(i) == null then result(i) = style)
    }
    result

  // Usings

  private[forge] val using = """(global\s+)?using\s+(static\s+|unsafe\s+)?(?:@?(\w+)\s*=\s*)?([\w.:@]+)(?:<.*>)?[\[\]?]*\s*;\s*(?://.*)?""".r
  /** A `using` that brings names, not one that closes a file at the end. */
  def isUsing(text: String): Boolean = using.matches(text)
  /** Global ones first, then plain, static and renamed ones; System stands above the others. */
  def order(text: String): String = text.trim match
    case using(global, static, alias, path) =>
      (if global != null then "0" else "1") + (if alias != null then "2" else if static != null then "1" else "0") + (if path == "System" || path.startsWith("System.") then "0" else "1") + path
    case other => "9" + other
