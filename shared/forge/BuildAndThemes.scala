package forge

import java.nio.file.{Files, Path, Paths}
import scala.util.Try

enum BuildTool(val displayName: String, val executable: String, val descriptor: String):
  case Maven extends BuildTool("Maven", "mvn", "pom.xml")
  case Gradle extends BuildTool("Gradle", "gradle", "build.gradle.kts")
  case CMake extends BuildTool("CMake", "cmake", "CMakeLists.txt")
  case Cargo extends BuildTool("Cargo", "cargo", "Cargo.toml")
  case Python extends BuildTool("Python", "python3", "pyproject.toml")
  case DotNet extends BuildTool(".NET", "dotnet", "a .sln, .slnx or .csproj file")
  case ScalaCli extends BuildTool("Scala CLI", "scala-cli", "project.scala")

enum PythonFramework(val title: String):
  case Django extends PythonFramework("Django")
  case Flask extends PythonFramework("Flask")
  case FastAPI extends PythonFramework("FastAPI")

  def runCommand(python: String): Seq[String] = this match
    case PythonFramework.Django  => Seq(python, "manage.py", "runserver")
    case PythonFramework.Flask   => Seq("flask", "--app", "app", "run", "--debug")
    case PythonFramework.FastAPI => Seq("uvicorn", "main:app", "--reload")

enum BuildTask(val title: String):
  case Configure extends BuildTask("Configure")
  case Clean extends BuildTask("Clean")
  case Build extends BuildTask("Build")
  case Test extends BuildTask("Test")
  case Run extends BuildTask("Run")

object BuildService:
  def locate(tool: BuildTool, pathValue: String = Option(System.getenv("PATH")).getOrElse("")): Option[String] =
    val standard = Seq(
      Paths.get("/opt/homebrew/bin", tool.executable),
      Paths.get(sys.props("user.home"), ".cargo", "bin", tool.executable)
    )
    (pathValue.split(java.io.File.pathSeparator).toSeq.filter(_.nonEmpty).map(dir => Paths.get(dir, tool.executable)) ++
      standard)
      .find(Files.isExecutable(_)).map(_.toString).orElse(PlatformTools.locate(tool.executable))

  /** The tool of a project, from its own files: the first whose project file is there (aivrelon-137). */
  def of(project: Path): Option[BuildTool] = BuildTool.values.find(descriptorExists(_, project))

  def descriptorExists(tool: BuildTool, project: Path): Boolean = tool match
    case BuildTool.Gradle => Files.isRegularFile(project.resolve("build.gradle")) ||
      Files.isRegularFile(project.resolve("build.gradle.kts"))
    case BuildTool.Python => Files.isRegularFile(project.resolve("pyproject.toml")) ||
      Files.isRegularFile(project.resolve("requirements.txt"))
    case BuildTool.DotNet =>
      Option(project.toFile.list()).exists(_.exists(name => Set("sln", "slnx", "csproj")(name.split('.').last)))
    case BuildTool.ScalaCli => Files.isRegularFile(project.resolve(tool.descriptor)) ||
      Option(project.toFile.list()).exists(_.exists(_.endsWith(".scala")))
    case _ => Files.isRegularFile(project.resolve(tool.descriptor))

  def command(tool: BuildTool, task: BuildTask, executable: String): Seq[String] = (tool, task) match
    case (BuildTool.Maven, BuildTask.Configure)    => Seq(executable, "--version")
    case (BuildTool.Maven, BuildTask.Clean)        => Seq(executable, "clean")
    case (BuildTool.Maven, BuildTask.Build)        => Seq(executable, "package")
    case (BuildTool.Maven, BuildTask.Test)         => Seq(executable, "test")
    case (BuildTool.Maven, BuildTask.Run)          => Seq(executable, "exec:java")
    case (BuildTool.Gradle, BuildTask.Configure)   => Seq(executable, "--version")
    case (BuildTool.Gradle, BuildTask.Clean)       => Seq(executable, "clean")
    case (BuildTool.Gradle, BuildTask.Build)       => Seq(executable, "build")
    case (BuildTool.Gradle, BuildTask.Test)        => Seq(executable, "test")
    case (BuildTool.Gradle, BuildTask.Run)         => Seq(executable, "run")
    case (BuildTool.CMake, BuildTask.Configure)    => Seq(executable, "-S", ".", "-B", "build")
    case (BuildTool.CMake, BuildTask.Clean)        => Seq(executable, "--build", "build", "--target", "clean")
    case (BuildTool.CMake, BuildTask.Build)        => Seq(executable, "--build", "build")
    case (BuildTool.CMake, BuildTask.Test)         => Seq("ctest", "--test-dir", "build")
    case (BuildTool.CMake, BuildTask.Run)          => Seq(executable, "--build", "build", "--target", "run")
    case (BuildTool.Cargo, BuildTask.Configure)    => Seq(executable, "--version")
    case (BuildTool.Cargo, BuildTask.Clean)        => Seq(executable, "clean")
    case (BuildTool.Cargo, BuildTask.Build)        => Seq(executable, "build")
    case (BuildTool.Cargo, BuildTask.Test)         => Seq(executable, "test")
    case (BuildTool.Cargo, BuildTask.Run)          => Seq(executable, "run")
    case (BuildTool.Python, BuildTask.Configure)   => Seq(executable, "--version")
    case (BuildTool.Python, BuildTask.Clean)       => Seq(executable, "--version")
    case (BuildTool.Python, BuildTask.Build)       => Seq(executable, "-m", "compileall", "-q", ".")
    case (BuildTool.Python, BuildTask.Test)        => Seq(executable, "-m", "pytest")
    case (BuildTool.Python, BuildTask.Run)         => Seq(executable, "app.py")
    case (BuildTool.DotNet, BuildTask.Configure)   => Seq(executable, "restore")
    case (BuildTool.ScalaCli, BuildTask.Configure) => Seq(executable, "version")
    case (BuildTool.ScalaCli, BuildTask.Clean)     => Seq(executable, "clean", ".")
    case (BuildTool.ScalaCli, BuildTask.Build)     => Seq(executable, "compile", ".")
    case (BuildTool.ScalaCli, BuildTask.Test)      => Seq(executable, "test", ".")
    case (BuildTool.ScalaCli, BuildTask.Run)       => Seq(executable, "run", ".")
    case (BuildTool.DotNet, task)                  => Seq(executable, task.productPrefix.toLowerCase)

case class ThemeDefinition(
  id: String,
  name: String,
  base: String,
  background: String,
  panel: String,
  text: String,
  muted: String,
  accent: String,
  codeBackground: String,
  /** Colours of the code by the names in `ThemeDefinition.codeColours`. What is missing is chosen by aivrelon. */
  code: Map[String, String] = Map.empty
):
  def serialized: String =
    def quote(value: String): String =
      value.flatMap {
        case '"'                => "\\\""
        case '\\'               => "\\\\"
        case '\n'               => "\\n"
        case '\r'               => "\\r"
        case '\t'               => "\\t"
        case char if char < ' ' => f"\\u${char.toInt}%04x"
        case char               => char.toString
      }
    Seq(
      "id" -> id,
      "name" -> name,
      "base" -> base,
      "background" -> background,
      "panel" -> panel,
      "text" -> text,
      "muted" -> muted,
      "accent" -> accent,
      "codeBackground" -> codeBackground
    ).map((key, value) => s""""$key":"${quote(value)}"""").mkString("{", ",", "}")

object ThemeDefinition:
  val codeColours: Vector[String] = Vector("codeText", "keyword", "string", "number", "comment", "type", "call")

object ThemeContract:
  private val hex = "^#[0-9a-fA-F]{6}$".r
  private val fields = Seq("id", "name", "base", "background", "panel", "text", "muted", "accent", "codeBackground")

  def contrast(first: String, second: String): Double =
    def luminance(color: String): Double =
      def channel(start: Int): Double =
        val value = Integer.parseInt(color.substring(start, start + 2), 16) / 255.0
        if value <= 0.04045 then value / 12.92 else Math.pow((value + 0.055) / 1.055, 2.4)
      0.2126 * channel(1) + 0.7152 * channel(3) + 0.0722 * channel(5)
    val a = luminance(first)
    val b = luminance(second)
    (Math.max(a, b) + 0.05) / (Math.min(a, b) + 0.05)

  def validate(theme: ThemeDefinition): Either[String, ThemeDefinition] =
    val colors = Seq(theme.background, theme.panel, theme.text, theme.muted, theme.accent, theme.codeBackground)
    if theme.id.trim.isEmpty || theme.name.trim.isEmpty then Left("Theme id and name are required")
    else if theme.base != "dark" && theme.base != "light" then Left("Theme base must be 'dark' or 'light'")
    else if !colors.forall(color => hex.matches(color)) then Left("All colors must use #RRGGBB")
    else if contrast(theme.text, theme.background) < 4.5 then Left("Text/background contrast must be at least 4.5:1")
    else if contrast(theme.accent, theme.codeBackground) < 3.0 then
      Left("Accent/code background contrast must be at least 3:1")
    else Right(theme)

  def parse(json: String): Either[String, ThemeDefinition] =
    if json == null || json.length > 16384 then return Left("Theme JSON is empty or too large")
    val cleaned = JsonContracts.lastObject(json) match
      case Left(reason) => return Left(reason)
      case Right(value) => value
    val entry = """"([^"\\]*+(?:\\.[^"\\]*+)*+)"\s*:\s*"([^"\\]*+(?:\\.[^"\\]*+)*+)"""".r
    def unescape(value: String): Either[String, String] =
      val result = new StringBuilder
      var index = 0
      while index < value.length do
        if value.charAt(index) != '\\' then result.append(value.charAt(index))
        else
          index += 1
          if index >= value.length then return Left("Invalid JSON escape")
          value.charAt(index) match
            case '"'  => result.append('"')
            case '\\' => result.append('\\')
            case '/'  => result.append('/')
            case 'b'  => result.append('\b')
            case 'f'  => result.append('\f')
            case 'n'  => result.append('\n')
            case 'r'  => result.append('\r')
            case 't'  => result.append('\t')
            case 'u'  =>
              if index + 4 >= value.length then return Left("Invalid Unicode escape")
              val hexValue = value.substring(index + 1, index + 5)
              val code = Try(Integer.parseInt(hexValue, 16)).toEither.left.map(_ => "Invalid Unicode escape")
              code match
                case Left(reason) => return Left(reason)
                case Right(char)  => result.append(char.toChar)
              index += 4
            case _ => return Left("Invalid JSON escape")
        index += 1
      Right(result.toString)
    val decoded = entry.findAllMatchIn(cleaned).toVector.map(item =>
      for
        key <- unescape(item.group(1))
        value <- unescape(item.group(2))
      yield key -> value
    )
    decoded.find(_.isLeft) match
      case Some(Left(reason)) => Left(reason)
      case _                  =>
        val pairs = decoded.collect { case Right(value) => value }
        val keys = pairs.map(_._1)
        if keys.distinct.size != keys.size then Left("Duplicate JSON fields are not allowed")
        else if keys.toSet != fields.toSet then Left(s"Expected exactly these fields: ${fields.mkString(", ")}")
        else
          val values = pairs.toMap
          validate(ThemeDefinition(
            values("id"),
            values("name"),
            values("base"),
            values("background"),
            values("panel"),
            values("text"),
            values("muted"),
            values("accent"),
            values("codeBackground")
          ))

  def generatorPrompt(mood: String): String =
    s"""Generate an IDE color theme for this request: ${mood.trim}.
       |Return ONLY one JSON object, no markdown and no explanation. Contract:
       |{"id":"kebab-id","name":"Display Name","base":"dark|light","background":"#RRGGBB","panel":"#RRGGBB","text":"#RRGGBB","muted":"#RRGGBB","accent":"#RRGGBB","codeBackground":"#RRGGBB"}
       |Requirements: text/background contrast >= 4.5:1, accent/codeBackground contrast >= 3:1. Muted text must remain readable. Use all nine fields exactly.""".stripMargin
