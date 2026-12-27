package forge

import scala.collection.mutable

case class Completion(label: String, insert: String, detail: String, fields: Vector[SnippetField] = Vector.empty, path: Option[String] = None, exact: Option[ServerCompletion] = None)
case class Diagnostic(line: Int, column: Int, message: String, suggestion: String, fixedCode: Option[String], source: String = "", warning: Boolean = false, file: Option[String] = None)

object CompletionEngine:
  private val common = Vector(
    Completion("if", "if condition {\n    \n}", "Conditional block"),
    Completion("for", "for item in items {\n    \n}", "Iteration"),
    Completion("println", "println(\"\")", "Console output")
  )
  private def snippet(label: String, text: String, detail: String, fields: (String, String)*): Completion =
    Completion(label, text, detail, fields.map(SnippetField(_, _)).toVector)
  private val script = Vector(
    snippet("function", "function $name$($input$) {\n    $END$\n}", "Function", "name" -> "name", "input" -> ""),
    snippet("arrow", "const $name$ = ($input$) => {\n    $END$\n};", "Arrow function", "name" -> "name", "input" -> ""),
    snippet("class", "class $Name$ {\n    constructor() {\n        $END$\n    }\n}", "Class", "Name" -> "Name"),
    snippet("if", "if ($condition$) {\n    $END$\n}", "Conditional block", "condition" -> "condition"),
    snippet("for", "for (const $item$ of $items$) {\n    $END$\n}", "Every item of a list", "item" -> "item", "items" -> "items"),
    snippet("try", "try {\n    $END$\n} catch (error) {\n    console.error(error);\n}", "Catch an error"),
    snippet("clog", "console.log($value$);", "Print a value", "value" -> "value"),
    snippet("import", "import { $name$ } from \"$module$\";", "Import", "name" -> "name", "module" -> "./module"),
    snippet("fetch", "const response = await fetch(\"$address$\");\nconst $data$ = await response.json();", "Load JSON", "address" -> "/api", "data" -> "data"))
  private val own = Set(Language.JavaScript, Language.TypeScript, Language.Html, Language.Css, Language.Json, Language.CSharp)
  private val byLanguage: Map[Language, Vector[Completion]] = Map(
    Language.Swift -> Vector(
      Completion("func", "func name() -> Void {\n    \n}", "Swift function"),
      Completion("guard", "guard condition else {\n    return\n}", "Early exit"),
      Completion("struct", "struct Name {\n    \n}", "Value type"),
      Completion("print", "print(\"\")", "Standard output")
    ),
    Language.Java -> Vector(
      Completion("main", "public static void main(String[] args) {\n    \n}", "Entry point"),
      Completion("record", "record Name() {}", "Java record"),
      Completion("sout", "System.out.println(\"\");", "System.out.println"),
      Completion("listOf", "List.of()", "Immutable list")
    ),
    Language.Kotlin -> Vector(
      Completion("fun", "fun name() {\n    \n}", "Kotlin function"),
      Completion("data class", "data class Name()", "Data class"),
      Completion("listOf", "listOf()", "List"),
      Completion("println", "println(\"\")", "Standard output")
    ),
    Language.Scala -> Vector(
      Completion("def", "def name(): Unit =\n  ", "Method"),
      Completion("case class", "case class Name()", "Data class"),
      Completion("@main", "@main def run(): Unit =\n  ", "Start of a program"),
      Completion("println", "println(\"\")", "Standard output")
    ),
    Language.Cpp -> Vector(
      Completion("for", "for (const auto& item : items) {\n    \n}", "Range-based for"),
      Completion("cout", "std::cout << \"\" << std::endl;", "Standard output"),
      Completion("struct", "struct Name {\n    \n};", "C++ struct"),
      Completion("vector", "std::vector<T>", "Dynamic array")
    ),
    Language.Go -> Vector(
      Completion("func", "func name() {\n    \n}", "Go function"),
      Completion("if err", "if err != nil {\n    return err\n}", "Error handling"),
      Completion("go", "go func() {\n    \n}()", "Goroutine"),
      Completion("fmt.Println", "fmt.Println(\"\")", "Standard output")
    ),
    Language.Rust -> Vector(
      Completion("fn", "fn name() {\n    \n}", "Rust function"),
      Completion("match", "match value {\n    _ => {}\n}", "Pattern matching"),
      Completion("impl", "impl Type {\n    \n}", "Implementation block"),
      Completion("println!", "println!(\"{}\");", "Standard output")
    ),
    Language.CSharp -> Vector(
      snippet("class", "public class $Name$\n{\n    $END$\n}", "Class", "Name" -> "Name"),
      snippet("record", "public record $Name$($Type$ $Value$);", "Record", "Name" -> "Name", "Type" -> "string", "Value" -> "Value"),
      snippet("interface", "public interface I$Name$\n{\n    $END$\n}", "Interface", "Name" -> "Name"),
      snippet("enum", "public enum $Name$\n{\n    $END$\n}", "Enum", "Name" -> "Name"),
      snippet("prop", "public $type$ $Name$ { get; set; }", "Property", "type" -> "string", "Name" -> "Name"),
      snippet("ctor", "public $Name$($input$)\n{\n    $END$\n}", "Constructor", "Name" -> "Name", "input" -> ""),
      snippet("method", "public $void$ $Name$($input$)\n{\n    $END$\n}", "Method", "void" -> "void", "Name" -> "Name", "input" -> ""),
      snippet("main", "public static void Main(string[] args)\n{\n    $END$\n}", "Entry point"),
      snippet("cw", "Console.WriteLine($value$);", "Print a value", "value" -> "value"),
      snippet("if", "if ($condition$)\n{\n    $END$\n}", "Conditional block", "condition" -> "condition"),
      snippet("for", "for (var $i$ = 0; $i$ < $count$; $i$++)\n{\n    $END$\n}", "Loop with a counter", "i" -> "i", "count" -> "count"),
      snippet("foreach", "foreach (var $item$ in $items$)\n{\n    $END$\n}", "Every item of a list", "item" -> "item", "items" -> "items"),
      snippet("try", "try\n{\n    $END$\n}\ncatch (Exception error)\n{\n    Console.Error.WriteLine(error);\n}", "Catch an error"),
      snippet("using", "using var $file$ = $open$;", "Closes at the end of the block", "file" -> "file", "open" -> "File.OpenRead(path)"),
      snippet("switch", "$value$ switch\n{\n    $case$ => $result$,\n    _ => $other$\n}", "Switch expression", "value" -> "value", "case" -> "1", "result" -> "\"one\"", "other" -> "\"other\""),
      snippet("fact", "[Fact]\npublic void $Works$()\n{\n    Assert.Equal($expected$, $actual$);\n}", "xUnit test", "Works" -> "Works", "expected" -> "expected", "actual" -> "actual"),
      snippet("mapget", "app.MapGet(\"$path$\", () => $result$);", "Answer to GET", "path" -> "/users", "result" -> "Results.Ok()")),
    Language.JavaScript -> script,
    Language.TypeScript -> (script ++ Vector(
      snippet("interface", "interface $Name$ {\n    $END$\n}", "TypeScript interface", "Name" -> "Name"),
      snippet("type", "type $Name$ = $value$;", "TypeScript type", "Name" -> "Name", "value" -> "string"),
      snippet("enum", "enum $Name$ {\n    $END$\n}", "TypeScript enum", "Name" -> "Name"))),
    Language.Html -> Vector(
      snippet("html5", "<!doctype html>\n<html lang=\"en\">\n<head>\n    <meta charset=\"utf-8\">\n    <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n    <title>$Title$</title>\n</head>\n<body>\n    $END$\n</body>\n</html>", "New page", "Title" -> "Title"),
      snippet("link", "<link rel=\"stylesheet\" href=\"$file$\">", "Style sheet", "file" -> "style.css"),
      snippet("script", "<script type=\"module\" src=\"$file$\"></script>", "Script", "file" -> "main.js")),
    Language.Css -> Vector(
      snippet("media", "@media (max-width: $width$) {\n    $END$\n}", "For small screens", "width" -> "600px"),
      snippet("flex", "display: flex;\nalign-items: $items$;\ngap: $gap$;", "Row of elements", "items" -> "center", "gap" -> "8px"),
      snippet("grid", "display: grid;\ngrid-template-columns: repeat($columns$, 1fr);\ngap: $gap$;", "Grid", "columns" -> "3", "gap" -> "8px")),
    Language.Json -> Vector.empty,
    Language.Python -> Vector(
      Completion("def", "def name():\n    ", "Python function"),
      Completion("class", "class Name:\n    ", "Python class"),
      Completion("fastapi", "@app.get(\"/\")\ndef endpoint():\n    return {}", "FastAPI endpoint"),
      Completion("flask", "@app.route(\"/\")\ndef endpoint():\n    return {}", "Flask route"),
      Completion("django", "def view(request):\n    return HttpResponse(\"\")", "Django view"),
      Completion("pytest", "def test_example():\n    assert True", "Pytest test")
    )
  )

  /** Short names that unfold into code, the ones IntelliJ IDEA has. */
  private val java = Vector(
    snippet("sout", "System.out.println($END$);", "System.out.println"),
    snippet("soutv", "System.out.println(\"$name$ = \" + $name$);$END$", "Print a name and its value", "name" -> "value"),
    snippet("souf", "System.out.printf(\"$format$\\n\", $value$);$END$", "System.out.printf", "format" -> "%s", "value" -> "value"),
    snippet("serr", "System.err.println($END$);", "System.err.println"),
    snippet("psvm", "public static void main(String[] args) {\n    $END$\n}", "public static void main"),
    snippet("main", "public static void main(String[] args) {\n    $END$\n}", "public static void main"),
    snippet("psfs", "public static final String $NAME$ = \"$value$\";$END$", "public static final String", "NAME" -> "NAME", "value" -> ""),
    snippet("fori", "for (int $i$ = 0; $i$ < $count$; $i$++) {\n    $END$\n}", "Loop with a counter", "i" -> "i", "count" -> "count"),
    snippet("iter", "for (var $item$ : $items$) {\n    $END$\n}", "Every item", "item" -> "item", "items" -> "items"),
    snippet("ifn", "if ($value$ == null) {\n    $END$\n}", "If null", "value" -> "value"),
    snippet("inn", "if ($value$ != null) {\n    $END$\n}", "If not null", "value" -> "value"),
    snippet("trycatch", "try {\n    $END$\n} catch (Exception e) {\n    throw new RuntimeException(e);\n}", "Catch an error"))
  private val templates: Map[Language, Vector[Completion]] = Map(
    Language.Java -> java,
    Language.Kotlin -> Vector(
      snippet("sout", "println($END$)", "println"),
      snippet("soutv", "println(\"$name$ = \" + $name$)$END$", "Print a name and its value", "name" -> "value"),
      snippet("serr", "System.err.println($END$)", "System.err.println"),
      snippet("main", "fun main() {\n    $END$\n}", "fun main"),
      snippet("fori", "for ($i$ in 0 until $count$) {\n    $END$\n}", "Loop with a counter", "i" -> "i", "count" -> "count"),
      snippet("iter", "for ($item$ in $items$) {\n    $END$\n}", "Every item", "item" -> "item", "items" -> "items"),
      snippet("ifn", "if ($value$ == null) {\n    $END$\n}", "If null", "value" -> "value")),
    Language.Scala -> Vector(
      snippet("sout", "println($END$)", "println"),
      snippet("main", "@main def $run$(): Unit =\n  $END$", "Start of a program", "run" -> "run"),
      snippet("iter", "for $item$ <- $items$ do\n  $END$", "Every item", "item" -> "item", "items" -> "items")),
    Language.Python -> Vector(snippet("main", "if __name__ == \"__main__\":\n    $END$", "Start of a program")),
    Language.Go -> Vector(snippet("main", "func main() {\n    $END$\n}", "func main")))

  /** How well a name fits what was typed, the lower the better: its beginning, the first letters of its parts
    * ("CV" for ContentView), or a piece from the middle. None when it does not fit.
    */
  def rank(name: String, typed: String): Option[Int] =
    if typed.isEmpty then Some(1)
    else if name == typed then Some(0)
    else if name.startsWith(typed) then Some(1)
    else if name.regionMatches(true, 0, typed, 0, typed.length) then Some(2)
    else if typed.length < 2 then None
    else if humps(name, typed, 0, 0) then Some(3)
    else if name.toLowerCase.contains(typed.toLowerCase) then Some(4)
    else Option.when(typed.length >= 3 && near(name, typed))(guess)
  private def humps(name: String, typed: String, at: Int, done: Int): Boolean =
    done == typed.length || {
      def starts(i: Int) = i == 0 || name(i).isUpper && !name(i - 1).isUpper || name(i - 1) == '_' || name(i - 1) == ' '
      // Either the next letter of this part, or the first letter of a later one. The first letter typed begins the name.
      (at until name.length).exists(i => name(i).toLower == typed(done).toLower && (if done == 0 then i == 0 else i == at || starts(i)) && humps(name, typed, i + 1, done + 1))
    }
  /** The fit of a name that is only found by forgiving a typo. */
  val guess = 5
  /** One wrong, missing, extra or swapped letter; two in a long word. The first letter is right, or swapped with the second. */
  private def near(name: String, typed: String): Boolean =
    val t = typed.toLowerCase
    val n = name.toLowerCase
    val allowed = if t.length < 7 then 1 else 2
    n.nonEmpty && (n(0) == t(0) || n.length > 1 && n(0) == t(1) && n(1) == t(0)) && {
      val beginning = n.take(t.length + allowed)
      // The distance from what was typed to every beginning of the name, swaps counted as one.
      var before = Array.empty[Int]
      var last = Array.tabulate(beginning.length + 1)(identity)
      for i <- 1 to t.length do
        val row = new Array[Int](beginning.length + 1)
        row(0) = i
        for j <- 1 to beginning.length do
          var best = math.min(last(j) + 1, row(j - 1) + 1).min(last(j - 1) + (if t(i - 1) == beginning(j - 1) then 0 else 1))
          if i > 1 && j > 1 && t(i - 1) == beginning(j - 2) && t(i - 2) == beginning(j - 1) then best = best.min(before(j - 2) + 1)
          row(j) = best
        before = last
        last = row
      last.drop((t.length - allowed).max(1)).exists(_ <= allowed)
    }
  private val identifier = "[A-Za-z_][A-Za-z0-9_]{2,}".r
  /** Names that the file already uses and that fit what is being typed, the word under the cursor left out. */
  def words(code: String, typed: String, caret: Int): Vector[Completion] =
    if typed.length < 2 then Vector.empty
    else identifier.findAllMatchIn(code).filterNot(found => found.start < caret && found.end >= caret).map(_.matched).filter(word => word != typed && rank(word, typed).nonEmpty)
      .take(2000).toVector.distinct.take(30).map(word => Completion(word, word, "in this file"))

  private val declaring = "(^|[^\\w.])(class|object|trait|def|val|var|enum|fun|record|interface|struct|type|given|fn|func)\\s+$".r

  /** A new name is being made up, so there is nothing to offer. `before` is the line up to where the word starts. */
  def naming(before: String): Boolean = declaring.findFirstIn(before).nonEmpty

  /** Nothing is offered by itself inside a comment or a string. `before` is the line up to the cursor. */
  def inText(language: Language, before: String): Boolean =
    var quote = 0.toChar
    var i = 0
    var comment = false
    while i < before.length && !comment do
      val char = before(i)
      if quote != 0 then
        if char == '\\' then i += 1 else if char == quote then quote = 0
      else if char == '"' || char == '\'' && language != Language.Rust then quote = char
      else comment = before.startsWith("//", i) || before.startsWith("/*", i) || char == '#' && language == Language.Python
      i += 1
    comment || quote != 0 || before.trim.startsWith("*")

  def completions(language: Language, prefix: String): Vector[Completion] =
    val normalized = prefix.trim.toLowerCase
    val short = templates.getOrElse(language,Vector.empty)
    (short ++ byLanguage.getOrElse(language,Vector.empty).filterNot(c => short.exists(_.label == c.label)) ++ (if own(language) then Vector.empty else common)).filter(c => normalized.isEmpty || c.label.toLowerCase.startsWith(normalized) || rank(c.label, prefix.trim).contains(guess))
      .distinctBy(_.label).sortBy(_.label)

  def predict(language: Language, beforeCaret: String): Option[String] =
    val line = beforeCaret.linesIterator.toSeq.lastOption.getOrElse("")
    val trimmed = line.trim
    if trimmed.isEmpty then None
    else if own(language) then Option.when((language == Language.JavaScript || language == Language.TypeScript) && trimmed.startsWith("if ") && trimmed.endsWith(")"))(" {\n    \n}")
    else if trimmed.endsWith("{") then Some("\n    ")
    else if trimmed == "if" then Some(" condition {\n    \n}")
    else if trimmed.endsWith("System.out.") then Some("println(\"\");")
    else if trimmed.endsWith("std::") then Some("cout << \"\";")
    else if trimmed == "if err" then Some(" != nil {\n    return err\n}")
    else if trimmed.startsWith("func ") && !trimmed.contains("{") then Some(" {\n    \n}")
    else if trimmed.startsWith("fun ") && !trimmed.contains("{") then Some(" {\n    \n}")
    else None

object DiagnosticsEngine:
  def analyze(code: String): Vector[Diagnostic] = analyze(code, blank(code))

  private val character = "'(\\\\u[0-9a-fA-F]{4}|\\\\.|[^\\\\'\n])'".r.pattern

  /** The text with strings in three quotes and single characters turned into spaces: what they hold is not code. */
  def blank(code: String): String =
    val read = code.toCharArray
    def hide(from: Int, to: Int): Unit = (from until to).foreach(at => if read(at) != '\n' then read(at) = ' ')
    val single = character.matcher(code)
    var i = 0
    while i < code.length do
      if code.startsWith("\"\"\"", i) then
        var end = code.indexOf("\"\"\"", i + 3)
        if end < 0 then i += 3
        else
          end += 3
          while end < code.length && code(end) == '"' do end += 1
          hide(i, end)
          i = end
      else if code(i) == '"' then
        i += 1
        while i < code.length && code(i) != '"' && code(i) != '\n' do i += (if code(i) == '\\' then 2 else 1)
        i += 1
      else if code(i) == '\'' && single.region(i, code.length).lookingAt() then
        hide(i, single.end)
        i = single.end
      else i += 1
    String(read)
  /** Looks at brackets and quotes. `read` is the code without comments and strings when it is known. */
  def analyze(code: String, read: String): Vector[Diagnostic] =
    val stack = mutable.Stack.empty[(Char, Int, Int)]
    val diagnostics = mutable.ArrayBuffer.empty[Diagnostic]
    val pairs = Map(')' -> '(', '}' -> '{', ']' -> '[')
    var line = 1
    var column = 0
    var inString = false
    var stringLine = 1
    var escaped = false
    var i = 0
    while i < code.length do
      val char = read.charAt(i)
      column += 1
      if char == '\n' then
        if inString then
          diagnostics += Diagnostic(stringLine, 1, "Unclosed string", "Add a closing quote", Some(insertAtLineEnd(code, stringLine, "\"")))
          inString = false
        line += 1
        column = 0
        escaped = false
      else if inString then
        if char == '"' && !escaped then inString = false
        escaped = char == '\\' && !escaped
        if char != '\\' then escaped = false
      else if char == '"' then
        inString = true
        stringLine = line
        escaped = false
      else if char == '(' || char == '{' || char == '[' then stack.push((char, line, column))
      else if pairs.contains(char) then
        if stack.nonEmpty && stack.head._1 == pairs(char) then stack.pop()
        else diagnostics += Diagnostic(line, column, s"Unexpected closing bracket '$char'", "Remove the character", Some(removeAt(code, i)))
      i += 1
    if inString then diagnostics += Diagnostic(stringLine, 1, "Unclosed string", "Add a closing quote", Some(code + "\""))
    stack.toVector.reverse.foreach((char, errorLine, errorColumn) =>
      val closing = pairs.find(_._2 == char).map(_._1).get
      diagnostics += Diagnostic(errorLine, errorColumn, s"Unclosed bracket '$char'", s"Add '$closing' at the end of the line", Some(insertAtLineEnd(code, errorLine, closing.toString)))
    )
    diagnostics.toVector.distinctBy(d => (d.line, d.column, d.message))

  private def removeAt(code: String, index: Int): String = code.substring(0, index) + code.substring(index + 1)

  private def insertAtLineEnd(code: String, line: Int, insertion: String): String =
    val lines = code.split("\\n", -1).toVector
    if line < 1 || line > lines.size then code + insertion
    else
      val index = line - 1
      (lines.take(index) ++ Seq(lines(index) + insertion) ++ lines.drop(index + 1)).mkString("\n")
