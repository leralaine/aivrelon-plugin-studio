package forge

import scala.collection.mutable

case class Completion(label: String, insert: String, detail: String, fields: Vector[SnippetField] = Vector.empty, path: Option[String] = None)
case class Diagnostic(line: Int, column: Int, message: String, suggestion: String, fixedCode: Option[String])

object CompletionEngine:
  private val common = Vector(
    Completion("if", "if condition {\n    \n}", "Conditional block"),
    Completion("for", "for item in items {\n    \n}", "Iteration"),
    Completion("println", "println(\"\")", "Console output")
  )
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
    Language.Python -> Vector(
      Completion("def", "def name():\n    ", "Python function"),
      Completion("class", "class Name:\n    ", "Python class"),
      Completion("fastapi", "@app.get(\"/\")\ndef endpoint():\n    return {}", "FastAPI endpoint"),
      Completion("flask", "@app.route(\"/\")\ndef endpoint():\n    return {}", "Flask route"),
      Completion("django", "def view(request):\n    return HttpResponse(\"\")", "Django view"),
      Completion("pytest", "def test_example():\n    assert True", "Pytest test")
    )
  )

  def completions(language: Language, prefix: String): Vector[Completion] =
    val normalized = prefix.trim.toLowerCase
    (byLanguage.getOrElse(language,Vector.empty) ++ common).filter(c => normalized.isEmpty || c.label.toLowerCase.startsWith(normalized))
      .distinctBy(_.label).sortBy(_.label)

  def predict(language: Language, beforeCaret: String): Option[String] =
    val line = beforeCaret.linesIterator.toSeq.lastOption.getOrElse("")
    val trimmed = line.trim
    if trimmed.isEmpty then None
    else if trimmed.endsWith("{") then Some("\n    ")
    else if trimmed == "if" then Some(" condition {\n    \n}")
    else if trimmed.endsWith("System.out.") then Some("println(\"\");")
    else if trimmed.endsWith("std::") then Some("cout << \"\";")
    else if trimmed == "if err" then Some(" != nil {\n    return err\n}")
    else if trimmed.startsWith("func ") && !trimmed.contains("{") then Some(" {\n    \n}")
    else if trimmed.startsWith("fun ") && !trimmed.contains("{") then Some(" {\n    \n}")
    else None

object DiagnosticsEngine:
  def analyze(code: String): Vector[Diagnostic] =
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
      val char = code.charAt(i)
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
