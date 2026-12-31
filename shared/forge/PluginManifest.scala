package forge

import com.google.gson.{JsonArray, JsonElement, JsonObject, JsonParser, Strictness}
import com.google.gson.stream.{JsonReader, JsonToken}
import java.io.StringReader
import java.nio.file.{Files, LinkOption, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** What a plugin may do through aivrelon. */
enum PluginPermission(val key: String, val meaning: String):
  case ReadFiles extends PluginPermission("files.read", "Read files of the open project")
  case WriteFiles extends PluginPermission("files.write", "Change files of the open project")
  case Run extends PluginPermission("run", "Start programs on this computer")
  case Ai extends PluginPermission("ai", "Send requests to your AI provider")
  case Full extends PluginPermission("full", "Change any part of aivrelon")

enum PluginLevel(val title: String):
  case Simple extends PluginLevel("Simple")
  case Script extends PluginLevel("Script")
  case FullAccess extends PluginLevel("Full access")

enum PluginAction:
  case Ask(text: String)
  case Insert(text: String)
  case Run(command: Vector[String])

  /** The script decides what happens. */
  case Script

case class PluginCommand(id: String, title: String, show: Set[String], shortcut: Option[String], action: PluginAction)
case class PluginSnippet(
  name: String,
  languages: Vector[Language],
  text: String,
  fields: Vector[SnippetField] = Vector.empty,
  description: String = ""
)

case class PluginManifest(
  id: String,
  name: String,
  version: String,
  description: String,
  author: String,
  commands: Vector[PluginCommand],
  snippets: Vector[PluginSnippet],
  themes: Vector[ThemeDefinition],
  main: Option[String],
  runtime: Vector[String],
  events: Set[String],
  jar: Option[String],
  entryClass: Option[String],
  icon: Option[String],
  declared: Set[PluginPermission],
  source: Option[PluginSource] = None,
  /** Full access: the code of the plugin runs on a thread of its own, and the window never waits for it. */
  background: Boolean = false
):
  val level: PluginLevel =
    if jar.nonEmpty then PluginLevel.FullAccess else if main.nonEmpty then PluginLevel.Script else PluginLevel.Simple

  /** Permissions that follow from the contents count too, so simple plugins need not list them. */
  val permissions: Set[PluginPermission] =
    declared ++ commands.map(_.action).collect {
      case PluginAction.Ask(_) => PluginPermission.Ai
      case PluginAction.Run(_) => PluginPermission.Run
    } ++ Option.when(jar.nonEmpty)(PluginPermission.Full)

  /** One line for the person: the kind of the plugin, its version and its author. */
  def details: String =
    (Vector(level.title, "version " + version) ++
      Vector(author).filter(_.nonEmpty).map("by " + _)).mkString(" · ")

/** One mistake in plugin.json: where it is and how to fix it. */
case class PluginProblem(field: String, message: String):
  override def toString: String = if field.isEmpty then message else s"$field: $message"

object PluginManifest:
  val fileName = "plugin.json"
  val api: Int = PluginFormat.api
  val places: Vector[String] = PluginFormat.places
  val placeholders: Vector[String] = PluginFormat.placeholders.map(_._1).filterNot(_.startsWith("input:"))

  /** What a script can hear about besides its own commands and panel. */
  val events: Vector[String] = PluginFormat.passive
  private val maxBytes = 1024 * 1024
  private val idPattern = PluginFormat.idPattern.r
  private val reserved = Set("con", "prn", "aux", "nul") ++ (1 to 9).flatMap(n => Seq("com" + n, "lpt" + n))

  /** Reads the plugin in this folder. Every mistake is reported at once. */
  def read(dir: Path): Either[Vector[PluginProblem], PluginManifest] =
    val file = dir.resolve(fileName)
    if !Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) then
      Left(Vector(PluginProblem("", "There is no plugin.json in this folder.")))
    else if Files.size(file) > maxBytes then Left(Vector(PluginProblem("", "plugin.json is larger than 1 MB.")))
    else
      Try(Files.readString(file)).toEither.left.map(_ => Vector(PluginProblem("", "plugin.json is not UTF-8 text.")))
        // The jar of a plugin with sources is built when it is installed.
        .flatMap(parse(_, insideFile(dir, _), PluginBuild.sources(dir).nonEmpty))

  private[forge] val jarRule =
    "Name a .jar file inside the plugin folder and outside of \"src\", for example \"my-plugin.jar\"."

  /** The jar as a plain path inside the plugin folder, however it is written. None for a name that a build may not
    * write to: the folder also holds plugin.json and the sources.
    */
  def jarPath(name: String): Option[String] =
    if name.startsWith("/") || name.exists(char => char < ' ' || "\\:*?\"<>|".contains(char)) then None
    else
      Try(Path.of(name).normalize.toString.replace('\\', '/')).toOption.filter { path =>
        val lower = path.toLowerCase(java.util.Locale.ROOT)
        lower.matches("(.*/)?[^/]+\\.jar") && !path.startsWith("../") && !lower.startsWith("src/")
      }

  /** `exists` tells whether the plugin folder has the file, `built` that the jar comes from the sources there. */
  def parse(
    json: String,
    exists: String => Boolean = _ => true,
    built: Boolean = false
  ): Either[Vector[PluginProblem], PluginManifest] =
    strict(json).left.map(message => Vector(PluginProblem("", message))).flatMap { root =>
      val problems = mutable.ArrayBuffer.empty[PluginProblem]
      val reader = Reader(root, "", problems)
      reader.only(PluginFormat.manifest.keys)
      reader.optional("$schema")
      reader.number("api").foreach(found =>
        if found != api then
          reader.fail("api", s"This version of aivrelon supports api $api, the plugin asks for $found.")
      )
      val id = reader.text("id")
      if id.nonEmpty && (!idPattern.matches(id) || reserved(id)) then
        reader.fail("id", "Use 1-64 lowercase Latin letters, digits and hyphens, for example \"my-plugin\".")
      val version = reader.text("version")
      if version.nonEmpty && !version.matches(PluginFormat.versionPattern) then
        reader.fail("version", "Use three numbers, for example \"1.0.0\".")
      def file(key: String): Option[String] = reader.optional(key).map { name =>
        // Such a file is there in the folder of the author, and never in an installed plugin.
        if name.split("[/\\\\]").exists(PluginStore.left) then
          reader.fail(key, s"aivrelon does not install \"$name\". Give the file another place or name.")
        else if !exists(name) && !(built && key == "jar" && jarPath(name).nonEmpty) then
          reader.fail(key, s"The plugin folder has no file \"$name\".")
        name
      }
      val main = file("main")
      val written = file("jar")
      if written.exists(jarPath(_).isEmpty) && !problems.exists(_.field == "jar") then reader.fail("jar", jarRule)
      // From here on there is one way to write it, for the build, the loader and the package.
      val jar = written.map(name => jarPath(name).getOrElse(name))
      val entry = reader.optional("class")
      val source = reader.obj("source").flatMap(sourceOf)
      if source.exists(_.build == "javac") && jar.isEmpty then
        reader.fail("jar", "Name the jar that the Java files in \"src\" become, for example \"my-plugin.jar\".")
      if jar.nonEmpty && entry.isEmpty then
        reader.fail("class", "Add the class to start, for example \"example.MyPlugin\".")
      if entry.nonEmpty && jar.isEmpty then reader.fail("jar", "Add the .jar file that contains the class.")
      val thread = reader.optional("thread", 20)
      thread.foreach(value => reader.oneOf("thread", value, Vector("window", "background")))
      if thread.nonEmpty && jar.isEmpty then reader.fail("thread", "It is only for plugins with a \"jar\".")
      if main.nonEmpty && jar.nonEmpty then
        reader.fail("main", "Use either \"main\" for a script or \"jar\" for full access, not both.")
      val runtime = reader.texts("runtime")
      if reader.has("runtime") && main.isEmpty then
        reader.fail("runtime", "It is only for plugins with a \"main\" script.")
      if runtime.exists(_.isBlank) then
        reader.fail("runtime", "List the program and its options, for example [\"deno\", \"run\"].")
      if runtime.isEmpty then
        main.filter(PluginScript.programs(_).isEmpty).foreach(name =>
          reader.fail(
            "runtime",
            s"Add the program that runs \"$name\", for example [\"deno\", \"run\"]. Only .py, .js, .rb and .sh are known by themselves."
          )
        )
      val heard = reader.texts("events")
      heard.zipWithIndex.foreach((name, index) => reader.oneOf(s"events[$index]", name, events))
      if heard.nonEmpty && main.isEmpty then reader.fail("events", "It is only for plugins with a \"main\" script.")
      val permissions = reader.texts("permissions").zipWithIndex.flatMap { (key, index) =>
        val known = PluginPermission.values.find(_.key == key)
        if known.isEmpty then
          reader.fail(s"permissions[$index]", unknown(key, PluginPermission.values.map(_.key).toVector))
        known
      }.toSet
      if permissions(PluginPermission.Full) && jar.isEmpty then
        reader.fail("permissions", "\"full\" is only for plugins with a \"jar\".")
      val manifest = PluginManifest(
        id,
        reader.text("name", 60),
        version,
        reader.optional("description", 300).getOrElse(""),
        reader.optional("author", 80).getOrElse(""),
        reader.objects("commands").map(command(_, main.nonEmpty || jar.nonEmpty)),
        reader.objects("snippets").map(snippet),
        reader.objects("themes").map(theme),
        main,
        runtime,
        heard.toSet,
        jar,
        entry,
        file("icon"),
        permissions,
        source,
        thread.contains("background")
      )
      def unique(field: String, ids: Vector[String]): Unit =
        ids.filter(_.nonEmpty).diff(ids.distinct).distinct.foreach(id =>
          reader.fail(field, s"\"$id\" is used more than once.")
        )
      unique("commands", manifest.commands.map(_.id))
      unique("commands", manifest.commands.flatMap(_.shortcut))
      unique("themes", manifest.themes.map(_.id))
      if manifest.commands.isEmpty && manifest.snippets.isEmpty && manifest.themes.isEmpty && main.isEmpty &&
        jar.isEmpty && problems.isEmpty
      then
        reader.fail("", "The plugin does nothing yet. Add \"commands\", \"snippets\", \"themes\", \"main\" or \"jar\".")
      if problems.isEmpty then Right(manifest) else Left(problems.toVector.distinct)
    }

  /** The source block. Its mistakes are named as source.<field>. */
  private def sourceOf(reader: Reader): Option[PluginSource] =
    reader.only(PluginFormat.source.keys)
    val repository = reader.text("repository", 200)
    if repository.nonEmpty then PluginSource.repositoryProblem(repository).foreach(reader.fail("repository", _))
    val ref = reader.text("ref", 200)
    if ref.nonEmpty && !PluginSource.validRef(ref) then
      reader.fail("ref", "Use a tag, a branch or a commit without spaces, for example \"v1.2.0\".")
    val build = reader.text("build", 20)
    if build.nonEmpty then reader.oneOf("build", build, PluginSource.builds)
    val platforms = reader.texts("platforms", 3)
    platforms.zipWithIndex.foreach((name, index) => reader.oneOf(s"platforms[$index]", name, PluginSource.systems))
    Some(PluginSource(repository, ref, build, platforms))

  private def command(reader: Reader, script: Boolean): PluginCommand =
    reader.only(PluginFormat.command.keys)
    val id = reader.text("id")
    if id.nonEmpty && !idPattern.matches(id) then reader.fail("id", "Use lowercase Latin letters, digits and hyphens.")
    val actions = Vector("ask", "insert", "run").filter(reader.has)
    val action = actions match
      case Vector("ask")    => PluginAction.Ask(reader.template("ask"))
      case Vector("insert") => PluginAction.Insert(reader.template("insert"))
      case Vector("run")    =>
        val command = reader.texts("run")
        if command.isEmpty || command.head.isBlank then
          reader.fail("run", "List the program and its arguments, for example [\"npm\", \"test\"].")
        else if command.head.contains("${") then
          reader.fail("run[0]", "The program name must be fixed. Use ${…} only in its arguments.")
        command.zipWithIndex.foreach((part, index) => reader.checkPlaceholders(s"run[$index]", part))
        PluginAction.Run(command)
      case Vector() if script => PluginAction.Script
      case found              =>
        reader.fail(
          "",
          if found.isEmpty then
            "Add what the command does: \"ask\", \"insert\", \"run\", or a \"main\" script or \"jar\" for the plugin."
          else s"Keep only one of ${found.map(quoted).mkString(", ")}."
        )
        PluginAction.Insert("")
    val show = reader.texts("show")
    show.zipWithIndex.foreach((place, index) =>
      if !places.contains(place) then reader.fail(s"show[$index]", unknown(place, places))
    )
    val shortcut = reader.optional("shortcut")
    shortcut.foreach(keys =>
      if !PluginShortcut.valid(keys) then
        reader.fail(
          "shortcut",
          "Write keys with + and include Shortcut, Ctrl or Alt, for example \"Shortcut+Shift+E\". Shortcut is Command on Mac and Ctrl on Windows."
        )
    )
    PluginCommand(id, reader.text("title", 60), if show.isEmpty then Set("search") else show.toSet, shortcut, action)

  private def snippet(reader: Reader): PluginSnippet =
    reader.only(PluginFormat.snippet.keys)
    val languages = reader.texts("languages").zipWithIndex.flatMap { (name, index) =>
      val known = Language.values.find(_.title.equalsIgnoreCase(name))
      if known.isEmpty then reader.fail(s"languages[$index]", unknown(name, Language.values.map(_.title).toVector))
      known
    }
    val fields = reader.objects("fields", 30).map { field =>
      field.only(PluginFormat.snippetField.keys)
      val name = field.text("name", 60)
      if name.nonEmpty && !SnippetField.valid(name) then
        field.fail("name", "Use letters, digits and _, for example \"NAME\".")
      SnippetField(name, field.plain("value", 1000))
    }
    PluginSnippet(
      reader.text("name", 60),
      if reader.has("languages") then languages else Language.values.toVector,
      reader.text("text", 20000),
      fields,
      reader.optional("description", 300).getOrElse("")
    )

  private def theme(reader: Reader): ThemeDefinition =
    val keys = PluginFormat.theme.keys
    reader.only(keys)
    val before = reader.count
    val Vector(id, name, base, background, panel, text, muted, accent, code) =
      keys.filterNot(ThemeDefinition.codeColours.contains).map(reader.text(_)): @unchecked
    val colours = ThemeDefinition.codeColours.flatMap(key => reader.optional(key).map(key -> _)).toMap
    colours.foreach((key, value) =>
      if !value.matches("#[0-9a-fA-F]{6}") then reader.fail(key, "Write a colour as #RRGGBB.")
    )
    val theme = ThemeDefinition(id, name, base, background, panel, text, muted, accent, code, colours)
    if reader.count == before then ThemeContract.validate(theme).left.foreach(reader.fail("", _))
    theme

  private def strict(json: String): Either[String, JsonObject] =
    val reader = JsonReader(StringReader(json.stripPrefix("\uFEFF")))
    reader.setStrictness(Strictness.STRICT)
    Try {
      val value = JsonParser.parseReader(reader)
      require(reader.peek() == JsonToken.END_DOCUMENT)
      value
    }.toEither.left.map(error =>
      "line (\\d+) column (\\d+)".r.findFirstMatchIn(Option(error.getMessage).getOrElse(""))
        .fold("plugin.json is not valid JSON.")(at =>
          s"plugin.json is not valid JSON near line ${at.group(1)}, column ${at.group(2)}. Check quotes, commas and brackets there."
        )
    ).flatMap(value =>
      if value.isJsonObject then Right(value.getAsJsonObject) else Left("plugin.json must start with { and end with }.")
    )

  /** Only a regular file inside the folder counts, never a link or a path that leads out. */
  private def insideFile(dir: Path, name: String): Boolean = Try {
    val root = dir.toRealPath()
    val file = root.resolve(name).normalize()
    file.startsWith(root) && file != root && Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) &&
    file.toRealPath() == file
  }.getOrElse(false)

  private def quoted(text: String): String = "\"" + text + "\""

  private def unknown(found: String, known: Vector[String]): String =
    val close = known.map(name => name -> distance(found.toLowerCase, name.toLowerCase)).minBy(_._2)
    if close._2 <= math.max(2, close._1.length / 3) then s"Unknown \"$found\". Did you mean \"${close._1}\"?"
    else s"Unknown \"$found\". Use ${known.map(quoted).mkString(", ")}."

  private def distance(a: String, b: String): Int =
    a.foldLeft((0 to b.length).toVector) { (row, char) =>
      b.indices.scanLeft(row.head + 1)((left, index) =>
        (left + 1).min(row(index + 1) + 1).min(row(index) + (if b(index) == char then 0 else 1))
      ).toVector
    }.last

  /** Reads one JSON object and collects problems under its path. */
  private[forge] final class Reader(json: JsonObject, path: String, problems: mutable.ArrayBuffer[PluginProblem]):
    def count: Int = problems.size
    def has(key: String): Boolean = json.has(key)
    def fail(key: String, message: String): Unit =
      problems += PluginProblem(if path.isEmpty then key else if key.isEmpty then path else path + "." + key, message)
    def oneOf(key: String, value: String, known: Vector[String]): Unit =
      if !known.contains(value) then fail(key, unknown(value, known))

    /** Text that may be empty or missing. */
    def plain(key: String, max: Int): String = Option(json.get(key)).fold("")(value =>
      string(value) match
        case None                            => fail(key, "Write text in quotes."); ""
        case Some(text) if text.length > max => fail(key, s"Keep it under $max characters."); ""
        case Some(text)                      => text
    )
    def flag(key: String): Boolean = Option(json.get(key)).exists { value =>
      val known = value.isJsonPrimitive && value.getAsJsonPrimitive.isBoolean
      if !known then fail(key, "Write true or false without quotes.")
      known && value.getAsBoolean
    }
    def decimal(key: String, default: Double): Double = Option(json.get(key)).fold(default) { value =>
      val found =
        Option.when(value.isJsonPrimitive && value.getAsJsonPrimitive.isNumber)(value.getAsDouble).filter(_.isFinite)
      if found.isEmpty then fail(key, "Write a number without quotes.")
      found.getOrElse(default)
    }
    def only(known: Vector[String]): Unit =
      json.keySet().asScala.filterNot(known.contains).foreach(key => fail(key, unknown(key, known)))
    private def string(value: JsonElement): Option[String] =
      Option.when(value.isJsonPrimitive && value.getAsJsonPrimitive.isString)(value.getAsString)
    def text(key: String, max: Int = 4000): String =
      if !has(key) then
        fail(key, "This field is required.")
        ""
      else optional(key, max).getOrElse("")
    def optional(key: String, max: Int = 4000): Option[String] = Option(json.get(key)).flatMap { value =>
      string(value) match
        case None                            => fail(key, "Write text in quotes."); None
        case Some(text) if text.isBlank      => fail(key, "This field is empty."); None
        case Some(text) if text.length > max => fail(key, s"Keep it under $max characters."); None
        case found                           => found
    }
    def template(key: String): String =
      val value = text(key, 20000)
      checkPlaceholders(key, value)
      value
    def checkPlaceholders(key: String, value: String): Unit =
      "\\$\\{([^}]*)}".r.findAllMatchIn(value).map(_.group(1)).foreach(name =>
        if name.startsWith("input:") then
          if name.drop(6).isBlank then fail(key, "Write the question, for example ${input:Class name}.")
        else if !placeholders.contains(name) then fail(key, unknown(name, placeholders :+ "input:Question"))
      )
    def number(key: String): Option[Int] =
      if !has(key) then
        fail(key, s"This field is required. Write ${PluginManifest.api}.")
        None
      else
        val value = json.get(key)
        val found =
          Option.when(value.isJsonPrimitive && value.getAsJsonPrimitive.isNumber)(value.getAsString.toIntOption).flatten
        if found.isEmpty then fail(key, "Write a whole number without quotes.")
        found
    private def array(key: String, limit: Int): Vector[JsonElement] = Option(json.get(key)) match
      case None                                          => Vector.empty
      case Some(value: JsonArray) if value.size <= limit => value.asScala.toVector
      case Some(_: JsonArray)                            => fail(key, s"Keep it to $limit items."); Vector.empty
      case Some(_)                                       => fail(key, "Write a list in square brackets."); Vector.empty
    def texts(key: String, limit: Int = PluginFormat.maxItems): Vector[String] =
      array(key, limit).zipWithIndex.flatMap { (value, index) =>
        val found = string(value)
        if found.isEmpty then fail(s"$key[$index]", "Write text in quotes.")
        found
      }

    /** Rows of a table: lists of text. */
    def tables(key: String, limit: Int): Vector[Vector[String]] = array(key, limit).zipWithIndex.map {
      case (row: JsonArray, _) if row.asScala.forall(string(_).isDefined) =>
        row.asScala.toVector.take(20).map(_.getAsString.take(1000))
      case (_, index) => fail(s"$key[$index]", "Write a list of texts."); Vector.empty
    }

    /** One object, for example "source". Its own mistakes are named with the path to it. */
    def obj(key: String): Option[Reader] = Option(json.get(key)).flatMap {
      case value: JsonObject => Some(Reader(value, if path.isEmpty then key else s"$path.$key", problems))
      case _                 => fail(key, "Write an object in curly brackets."); None
    }
    def objects(key: String, limit: Int = PluginFormat.maxItems): Vector[Reader] =
      array(key, limit).zipWithIndex.flatMap {
        case (value: JsonObject, index) =>
          Some(Reader(value, if path.isEmpty then s"$key[$index]" else s"$path.$key[$index]", problems))
        case (_, index) => fail(s"$key[$index]", "Write an object in curly brackets."); None
      }
