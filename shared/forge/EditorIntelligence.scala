package forge

import scala.collection.mutable
import scala.util.matching.Regex

case class Completion(label: String, insert: String, detail: String, fields: Vector[SnippetField] = Vector.empty)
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

object ImportTools:
  private val javaKotlinImport = "^\\s*import\\s+([a-zA-Z0-9_.]+)\\s*;?\\s*$".r

  def organize(language: Language, code: String): String =
    val lines = code.split("\\n", -1).toVector
    val importIndexes = lines.indices.filter(i => isImport(language, lines(i)))
    if importIndexes.isEmpty then code
    else
      val sorted = importIndexes.map(lines).distinct.sorted
      val replacements = importIndexes.zipAll(sorted, -1, "")
        .filter(_._1 >= 0).toMap
      val kept = lines.indices.map(i => replacements.get(i) match
        case Some(value) => value
        case None => lines(i)
      ).filterNot(line => line.isEmpty && importIndexes.exists(idx => lines(idx).isEmpty))
      kept.mkString("\n")

  def removeUnused(language: Language, code: String): String = language match
    case Language.Java | Language.Kotlin =>
      val lines = code.split("\\n", -1).toVector
      val body = lines.filterNot(javaKotlinImport.matches).mkString("\n")
      lines.filter {
        case javaKotlinImport(path) if !path.endsWith(".*") && !path.startsWith("kotlin.") =>
          val symbol = path.split('.').last
          body.matches(s"(?s).*\\b${Regex.quote(symbol)}\\b.*")
        case _ => true
      }.mkString("\n")
    case Language.Go =>
      val lines = code.split("\\n", -1).toVector
      val body = lines.filterNot(_.trim.startsWith("\"")).mkString("\n")
      lines.filter { line =>
        val trimmed = line.trim
        if trimmed.matches("\"[a-z0-9_./-]+\"") then
          val path = trimmed.stripPrefix("\"").stripSuffix("\"")
          val symbol = path.split('/').last
          body.contains(symbol + ".")
        else true
      }.mkString("\n")
    case _ => code

  def autoImport(language: Language, code: String): String = language match
    case Language.Java =>
      val required = Seq("java.util.List" -> "List<", "java.util.Optional" -> "Optional<", "java.time.Instant" -> "Instant.")
      required.foldLeft(code)((current, item) =>
        if current.contains(item._2) && !current.contains("import " + item._1) then addJavaLikeImport(current, item._1) else current
      )
    case Language.Kotlin =>
      if code.contains("Instant.") && !code.contains("import java.time.Instant") then addJavaLikeImport(code, "java.time.Instant") else code
    case Language.Cpp =>
      val required = Seq("vector" -> "std::vector", "iostream" -> "std::cout")
      required.foldLeft(code)((current, item) =>
        if current.contains(item._2) && !current.contains(s"#include <${item._1}>") then s"#include <${item._1}>\n" + current else current
      )
    case Language.Go =>
      val required = Seq("fmt" -> "fmt.", "net/http" -> "http.")
      required.foldLeft(code)((current, item) =>
        if current.contains(item._2) && !current.contains("\"" + item._1 + "\"") then addGoImport(current, item._1) else current
      )
    case Language.Swift | Language.Rust | Language.Python | Language.Text => code

  private def isImport(language: Language, line: String): Boolean = language match
    case Language.Java | Language.Kotlin | Language.Swift | Language.Rust => line.trim.startsWith("import ") || line.trim.startsWith("use ")
    case Language.Text => false
    case Language.Python => line.trim.startsWith("import ") || line.trim.startsWith("from ")
    case Language.Cpp => line.trim.startsWith("#include")
    case Language.Go => line.trim.startsWith("import ") || line.trim.matches("\"[a-z0-9_./-]+\"")

  private def addJavaLikeImport(code: String, path: String): String =
    val lines = code.split("\\n", -1).toVector
    val index = lines.indexWhere(_.trim.startsWith("package ")) match
      case -1 => 0
      case value => value + 1
    (lines.take(index) ++ Seq(s"import $path") ++ lines.drop(index)).mkString("\n")

  private def addGoImport(code: String, path: String): String =
    if code.contains("import (") then code.replaceFirst("import \\(\\n", s"import (\\n    \"$path\"\\n")
    else if code.contains("import \"") then code.replaceFirst("import \"([^\"]+)\"", s"import (\\n    \"$path\"\\n    \"$$1\"\\n)")
    else
      val lines = code.split("\\n", -1).toVector
      val index = lines.indexWhere(_.trim.startsWith("package ")) match
        case -1 => 0
        case value => value + 1
      (lines.take(index) ++ Seq("", "import (", s"    \"$path\"", ")") ++ lines.drop(index)).mkString("\n")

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
