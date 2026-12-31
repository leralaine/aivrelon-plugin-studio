package forge

import com.google.gson.{GsonBuilder, JsonArray, JsonElement, JsonObject, JsonParser}
import java.io.{ByteArrayInputStream, InputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path}
import java.util.zip.ZipInputStream
import javafx.scene.paint.Color
import javax.xml.XMLConstants
import javax.xml.parsers.DocumentBuilderFactory
import org.w3c.dom.Element
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** How a part of a JetBrains plugin gets into aivrelon. */
enum PortLevel(val title: String):
  case Ready extends PortLevel("Comes over by itself")
  case WithAi extends PortLevel("Needs its source code and AI, in Plugin Studio")
  case No extends PortLevel("Cannot come over")
case class PortPart(level: PortLevel, count: Int, what: String, why: String = "")

/** What was found and made of it. `manifest` is the text of plugin.json, when something came over by itself. */
case class PortReport(
  name: String,
  version: String,
  vendor: String,
  licence: Option[String],
  paid: Boolean,
  parts: Vector[PortPart],
  notes: Vector[String],
  manifest: Option[String],
  /** The file that the licence was read from. */
  licenceFrom: Option[String] = None
):
  def text: String =
    val head = Vector(
      "From JetBrains: " + name + " " + version + (if vendor.isEmpty then "" else " by " + vendor),
      if paid then "This is a paid plugin. Only its author may allow you to port its code."
      else
        licence.fold("No licence was found in the file. Ask the author before you give the result to others.")(
          "Licence: " + _ + licenceFrom.fold("")(file => s" (the first line of $file)")
        )
    )
    val groups = PortLevel.values.toVector.flatMap { level =>
      val found = parts.filter(_.level == level)
      if found.isEmpty then Vector.empty
      else
        (level.title + ":") +:
          found.map(part => s"•  ${part.count} ${part.what}" + (if part.why.isEmpty then "" else " — " + part.why))
    }
    (head ++ groups ++ (if notes.isEmpty then Vector.empty else "Good to know:" +: notes.map("•  " + _))).mkString("\n")

/** Reads plugins of IntelliJ IDEA and its relatives. Nothing of their code is ever started. */
object JetBrainsImport:
  private val maxEntries = 200000
  private val maxFile = 4 * 1024 * 1024
  private val maxTotal = 300L * 1024 * 1024
  private val useful = Vector(".xml", ".json", ".icls", ".properties")

  /** Whether this looks like something from JetBrains rather than a plugin of aivrelon. */
  def recognizes(source: Path): Boolean =
    val name = source.getFileName.toString.toLowerCase
    if Files.isDirectory(source) then
      !Files.exists(source.resolve(PluginManifest.fileName)) &&
      descriptors.exists(place => Files.isRegularFile(source.resolve(place)))
    else if Vector(".icls", ".theme.json", ".jar", ".xml").exists(name.endsWith) then true
    else
      name.endsWith(".zip") &&
      !has(source, entry => entry.count(_ == '/') <= 1 && entry.split('/').last == PluginManifest.fileName)
  private val descriptors =
    Vector("META-INF/plugin.xml", "resources/META-INF/plugin.xml", "src/main/resources/META-INF/plugin.xml")

  /** The folder of the plugin that this descriptor belongs to, "" for the chosen folder itself. */
  def module(descriptor: String): Option[String] = descriptors.sortBy(-_.length).find(place =>
    descriptor == place || descriptor.endsWith("/" + place)
  ).map(place => descriptor.stripSuffix(place).stripSuffix("/"))
  private def has(zip: Path, test: String => Boolean): Boolean =
    Try(Using.resource(java.util.zip.ZipFile(zip.toFile))(_.entries().asScala.exists(entry =>
      test(entry.getName)
    ))).getOrElse(false)

  /** Only the files that can matter, by their path inside the jar or the resources folder. */
  private def load(source: Path, own: String => Boolean, beside: Vector[(String, Path)]): Map[String, Array[Byte]] =
    val found = mutable.LinkedHashMap.empty[String, Array[Byte]]
    var entries = 0
    var total = 0L
    def licence(name: String): Boolean = name.toLowerCase.split('/').last.matches("(licen[sc]e|copying)(\\.(txt|md))?")
    def wanted(name: String): Boolean = useful.exists(name.toLowerCase.endsWith) || licence(name)
    def limited(input: InputStream): Array[Byte] =
      val bytes = input.readNBytes(maxFile + 1)
      total += bytes.length
      if total > maxTotal then throw PluginError(Vector(PluginProblem("", "The plugin is too large.")))
      if bytes.length > maxFile then Array.emptyByteArray else bytes
    def archive(input: InputStream, depth: Int): Unit =
      val zip = ZipInputStream(input)
      Iterator.continually(zip.getNextEntry).takeWhile(_ != null).foreach { entry =>
        entries += 1
        if entries > maxEntries then throw PluginError(Vector(PluginProblem("", "The plugin has too many files.")))
        val name = entry.getName
        // The libraries of a plugin lie in its lib folder, one level deep.
        if depth == 0 && name.matches("([^/]+/)?lib/[^/]+\\.jar") then archive(zip, 1)
        else if !entry.isDirectory && wanted(name) then
          val bytes = limited(zip)
          if bytes.nonEmpty && !found.contains(name) then found(name) = bytes
      }
    if Files.isDirectory(source) then
      val root = source.toRealPath()
      val base = descriptors.map(root.resolve).find(Files.isRegularFile(_)).map(_.getParent.getParent).getOrElse(root)
      val all = Using.resource(Files.walk(base))(_.iterator().asScala.filter(Files.isRegularFile(
        _,
        LinkOption.NOFOLLOW_LINKS
      )).take(maxEntries).toVector)
      def place(file: Path) = root.relativize(file).toString.replace('\\', '/')
      // A plugin in a folder inside this one is another plugin.
      val others = all.map(place).flatMap(module).filter(other =>
        other.nonEmpty && !base.startsWith(root.resolve(other))
      ).distinct
      all.filter(file => own(place(file)) && !others.exists(other => place(file).startsWith(other + "/"))).foreach {
        file =>
          val name = base.relativize(file).toString.replace('\\', '/')
          if wanted(name) then found(name) = Using.resource(Files.newInputStream(file))(limited)
      }
      // The one of the whole folder counts for a module without its own. A link could lead to any file.
      Vector("LICENSE", "LICENSE.txt", "LICENSE.md").filterNot(found.contains).map(root.resolve)
        .find(Files.isRegularFile(_, LinkOption.NOFOLLOW_LINKS)).foreach(file =>
          found(file.getFileName.toString) = Using.resource(Files.newInputStream(file))(limited)
        )
    else if Vector(".jar", ".zip").exists(source.toString.toLowerCase.endsWith) then
      Using.resource(Files.newInputStream(source))(archive(_, 0))
    else found(source.getFileName.toString) = Using.resource(Files.newInputStream(source))(limited)
    beside.foreach { (name, file) =>
      // The licence of another module is not the one of the plugin.
      if wanted(name) && !licence(name) && !found.contains(name) then
        found(name) = Using.resource(Files.newInputStream(file))(limited)
    }
    found.toMap

  // XML without doors to the outside: no DTD, no other files, no network.
  private def xml(bytes: Array[Byte]): Option[Element] = Try {
    val factory = DocumentBuilderFactory.newInstance()
    factory.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true)
    factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true)
    factory.setXIncludeAware(false)
    factory.setExpandEntityReferences(false)
    val builder = factory.newDocumentBuilder()
    builder.setErrorHandler(null)
    builder.parse(ByteArrayInputStream(bytes)).getDocumentElement
  }.toOption
  extension (element: Element)
    private def children: Vector[Element] =
      Iterator.iterate(element.getFirstChild)(_.getNextSibling).takeWhile(_ != null).collect { case child: Element =>
        child
      }.toVector
    private def named(name: String): Vector[Element] = children.filter(_.getTagName == name)
    private def child(name: String): Option[Element] = named(name).headOption
    private def value(name: String): String = child(name).fold("")(_.getTextContent.trim)

  private[forge] def document(bytes: Array[Byte]): Option[Element] = xml(bytes)
  private[forge] def all(element: Element, name: String): Vector[Element] = element.named(name)

  /** <option name="NAME" value="…"/> */
  private[forge] def option(element: Element, name: String): Option[String] =
    element.named("option").find(_.getAttribute("name") == name).map(_.getAttribute("value")).filter(_.nonEmpty)

  /** `own` tells which files of a folder belong to the plugin, by their path inside the folder. `beside` are resources
    * of modules that lie elsewhere, by their names inside the jar; the files of the plugin itself come first.
    */
  def read(
    source: Path,
    own: String => Boolean = _ => true,
    beside: Vector[(String, Path)] = Vector.empty
  ): PortReport =
    val files = load(source, own, beside)
    val plugins = files.toVector.filter(_._1.matches("(.*/)?META-INF/[^/]+\\.xml")).sortBy((name, _) =>
      !name.endsWith("META-INF/plugin.xml")
    ).flatMap((_, bytes) => xml(bytes)).filter(_.getTagName == "idea-plugin")
    val main = plugins.find(_.child("name").nonEmpty).orElse(plugins.headOption)
    val fallback = source.getFileName.toString.replaceAll("(?i)(\\.theme\\.json|\\.[a-z]+)$", "")
    val name = main.map(_.value("name")).filter(_.nonEmpty).getOrElse(fallback)
    val extensions = plugins.flatMap(_.named("extensions")).flatMap(_.children)
    def tag(element: Element) = element.getTagName.stripPrefix("com.intellij.")
    def number(test: String => Boolean) = extensions.count(element => test(tag(element)))
    val notes = mutable.LinkedHashSet.empty[String]
    val (themes, themeNotes) = JetBrainsThemes.convert(files)
    val (snippets, snippetNotes) = JetBrainsTemplates.convert(files, xml(_))
    val commands = JetBrainsTools.convert(files, xml(_))
    notes ++= themeNotes ++= snippetNotes
    def cut[A](list: Vector[A], what: String)(called: A => String): Vector[A] =
      if list.size > PluginFormat.maxItems then
        notes +=
          s"Only the first ${PluginFormat.maxItems} of ${list.size} $what fit into one plugin. Left out: ${list.drop(PluginFormat.maxItems).map(called).mkString(", ")}."
      list.take(PluginFormat.maxItems)
    val (kept, sets, tools) =
      (cut(themes, "themes")(_.name), cut(snippets, "snippets")(_.name), cut(commands, "commands")(_.title))
    val actions = plugins.flatMap(_.named("actions")).map(count(_, "action")).sum
    def isCheck(t: String) = t == "localInspection" || t == "globalInspection" || t == "annotator" ||
      t == "externalAnnotator"
    def isServer(t: String) = t.startsWith("lsp") || t.contains(".lsp")
    val parts = Vector(
      PortPart(PortLevel.Ready, kept.size, plural(kept.size, "theme")),
      PortPart(PortLevel.Ready, sets.size, plural(sets.size, "snippet")),
      PortPart(PortLevel.Ready, tools.size, plural(tools.size, "command")),
      PortPart(PortLevel.WithAi, actions, plural(actions, "action"), "work with simple text can usually be rewritten"),
      PortPart(
        PortLevel.WithAi,
        number(_ == "toolWindow"),
        plural(number(_ == "toolWindow"), "tool window"),
        "can become a panel"
      ),
      PortPart(
        PortLevel.WithAi,
        number(_ == "statusBarWidgetFactory"),
        plural(number(_ == "statusBarWidgetFactory"), "status bar item"),
        "can be rewritten with full access"
      ),
      PortPart(
        PortLevel.No,
        number(isCheck),
        plural(number(isCheck), "code check"),
        "they need the code model of IntelliJ"
      ),
      PortPart(
        PortLevel.No,
        number(t => t == "intentionAction" || t.startsWith("rename") || t.startsWith("refactoring")),
        "quick fixes and refactorings",
        "they need the code model of IntelliJ"
      ),
      PortPart(
        PortLevel.No,
        number(t =>
          t.startsWith("lang.") || t.startsWith("completion.") || t.startsWith("psi.") || t == "fileType" ||
            t.endsWith("Index")
        ),
        "parts of language support",
        "they need the code model of IntelliJ"
      ),
      PortPart(
        PortLevel.No,
        number(isServer),
        plural(number(isServer), "language server"),
        "aivrelon cannot use them yet"
      )
    ).filter(_.count > 0)
    // Deeper ones belong to libraries inside the plugin.
    val (licence, licenceFrom) = files.toVector.sortBy((path, _) => (path.count(_ == '/'), path)).collectFirst {
      case (path, bytes)
          if path.matches("([^/.][^/]*/|META-INF/)?[^/]+") &&
            !path.toLowerCase.matches("(libs?|vendor|vendors|third[-_ ]?party|node_modules|external|deps)/.*") &&
            path.split('/').last.toLowerCase.matches("(licen[sc]e|copying)(\\.(txt|md))?") &&
            licenceName(String(bytes, UTF_8)).nonEmpty => (licenceName(String(bytes, UTF_8)), Some(path))
    }.getOrElse((None, None))
    val vendor = main.map(_.value("vendor")).getOrElse("").take(60)
    val version = "\\d{1,6}(\\.\\d{1,6}){0,2}".r.findFirstIn(
      main.map(_.value("version")).getOrElse("")
    ).getOrElse("1.0.0").split('.').padTo(3, "0").map(_.toInt).mkString(".")
    val manifest =
      Option.when(kept.nonEmpty || sets.nonEmpty || tools.nonEmpty)(write(name, version, vendor, kept, sets, tools))
    PortReport(
      name.take(60),
      version,
      vendor,
      licence,
      plugins.exists(_.child("product-descriptor").nonEmpty),
      parts,
      notes.toVector,
      manifest,
      licenceFrom
    )

  /** The first line that says something: "MIT License", "Apache License". */
  def licenceName(text: String): Option[String] =
    text.linesIterator.map(_.replaceAll("^[\\s*/#=-]+|[\\s*/#=-]+$", "")).find(_.exists(_.isLetter)).map(_.take(80))

  private def count(element: Element, name: String): Int =
    element.children.map(child => (if child.getTagName == name then 1 else 0) + count(child, name)).sum
  private def plural(count: Int, one: String) = if count == 1 then one else one + "s"

  /** A folder that installs like any other plugin. */
  def make(report: PortReport, folder: Path): Unit =
    report.manifest.foreach(text => Files.writeString(folder.resolve(PluginManifest.fileName), text))

  def slug(name: String): String =
    val plain = java.text.Normalizer.normalize(
      name,
      java.text.Normalizer.Form.NFD
    ).toLowerCase.replaceAll("[^a-z0-9]+", "-").replaceAll("^-+|-+$", "").take(50).replaceAll("-+$", "")
    if plain.isEmpty then "jetbrains-plugin" else plain + "-jb"

  private def write(
    name: String,
    version: String,
    vendor: String,
    themes: Vector[ThemeDefinition],
    snippets: Vector[PluginSnippet],
    commands: Vector[PluginCommand]
  ): String =
    def obj(pairs: (String, JsonElement | String)*): JsonObject =
      val result = JsonObject()
      pairs.foreach {
        case (key, text: String)      => result.addProperty(key, text)
        case (key, json: JsonElement) => result.add(key, json)
      }
      result
    def list(items: Vector[JsonElement]): JsonArray = { val result = JsonArray(); items.foreach(result.add); result }
    def texts(items: Vector[String]): JsonArray = { val result = JsonArray(); items.foreach(result.add(_)); result }
    val root = obj("id" -> slug(name), "name" -> name.take(60), "version" -> version)
    root.addProperty("api", PluginManifest.api)
    root.addProperty("description", s"Ported from the JetBrains plugin ${name.take(100)}.")
    if vendor.nonEmpty then root.addProperty("author", vendor)
    if commands.nonEmpty then
      root.add(
        "commands",
        list(commands.map { command =>
          val PluginAction.Run(parts) = command.action: @unchecked
          obj("id" -> command.id, "title" -> command.title, "show" -> texts(Vector("search")), "run" -> texts(parts))
        })
      )
    if snippets.nonEmpty then
      root.add(
        "snippets",
        list(snippets.map { snippet =>
          val json = obj("name" -> snippet.name, "text" -> snippet.text)
          if snippet.languages.size < Language.values.length then
            json.add("languages", texts(snippet.languages.map(_.title)))
          if snippet.description.nonEmpty then json.addProperty("description", snippet.description)
          json.add("fields", list(snippet.fields.map(field => obj("name" -> field.name, "value" -> field.value))))
          if snippet.fields.isEmpty then json.remove("fields")
          json
        })
      )
    if themes.nonEmpty then
      root.add(
        "themes",
        list(themes.map { t =>
          obj((Vector(
            "id" -> t.id,
            "name" -> t.name,
            "base" -> t.base,
            "background" -> t.background,
            "panel" -> t.panel,
            "text" -> t.text,
            "muted" -> t.muted,
            "accent" -> t.accent,
            "codeBackground" -> t.codeBackground
          ) ++ ThemeDefinition.codeColours.flatMap(key => t.code.get(key).map(key -> _)))*)
        })
      )
    GsonBuilder().setPrettyPrinting().disableHtmlEscaping().create().toJson(root)

/** Themes of the window (.theme.json) and colour schemes of the editor (.icls or .xml). */
object JetBrainsThemes:
  private case class Scheme(name: String, parent: String, colours: Map[String, String]):
    def dark: Boolean = colours.get(
      "background"
    ).map(c => Theme.luminance(Color.web(c)) < .25).getOrElse(!parent.matches("(?i)default|intellij light|light"))

  /** Where IntelliJ starts from, when a theme says nothing about a colour. */
  private val dark = Map(
    "background" -> "#3c3f41",
    "panel" -> "#3c3f41",
    "text" -> "#bbbbbb",
    "muted" -> "#8c8c8c",
    "accent" -> "#4a88c7",
    "code" -> "#2b2b2b"
  )
  private val light = Map(
    "background" -> "#f2f2f2",
    "panel" -> "#ffffff",
    "text" -> "#1a1a1a",
    "muted" -> "#6e6e6e",
    "accent" -> "#2675bf",
    "code" -> "#ffffff"
  )

  private val darkCode = Map(
    "background" -> "#2b2b2b",
    "codeText" -> "#a9b7c6",
    "keyword" -> "#cc7832",
    "string" -> "#6a8759",
    "number" -> "#6897bb",
    "comment" -> "#808080",
    "type" -> "#a9b7c6",
    "call" -> "#a9b7c6"
  )
  private val lightCode = Map(
    "background" -> "#ffffff",
    "codeText" -> "#000000",
    "keyword" -> "#000080",
    "string" -> "#008000",
    "number" -> "#0000ff",
    "comment" -> "#808080",
    "type" -> "#000000",
    "call" -> "#000000"
  )

  private val interface = Vector(
    "background" -> Vector("*.background", "Panel.background", "MainWindow.background", "TitlePane.background"),
    "panel" -> Vector(
      "ToolWindow.background",
      "SideBar.background",
      "Tree.background",
      "Panel.background",
      "Popup.background",
      "*.background"
    ),
    "text" -> Vector("*.foreground", "Label.foreground", "Panel.foreground", "Tree.foreground"),
    "muted" -> Vector(
      "*.infoForeground",
      "Label.infoForeground",
      "Component.infoForeground",
      "Label.disabledForeground",
      "*.disabledForeground",
      "*.disabledText"
    ),
    "accent" -> Vector(
      "Button.default.startBackground",
      "Button.default.background",
      "Component.focusColor",
      "Component.focusedBorderColor",
      "TabbedPane.underlineColor",
      "EditorTabs.underlineColor",
      "DefaultTabs.underlineColor",
      "ProgressBar.progressColor",
      "Link.activeForeground",
      "*.selectionBackground"
    )
  )
  private val attributes = Vector(
    "keyword" -> Vector("DEFAULT_KEYWORD", "JAVA_KEYWORD", "KOTLIN_KEYWORD"),
    "string" -> Vector("DEFAULT_STRING", "JAVA_STRING"),
    "number" -> Vector("DEFAULT_NUMBER", "JAVA_NUMBER"),
    "comment" -> Vector("DEFAULT_LINE_COMMENT", "DEFAULT_BLOCK_COMMENT", "JAVA_LINE_COMMENT"),
    "type" -> Vector("DEFAULT_CLASS_NAME", "DEFAULT_CLASS_REFERENCE", "CLASS_NAME_ATTRIBUTES"),
    "call" -> Vector(
      "DEFAULT_FUNCTION_CALL",
      "DEFAULT_FUNCTION_DECLARATION",
      "METHOD_CALL_ATTRIBUTES",
      "METHOD_DECLARATION_ATTRIBUTES"
    )
  )

  def convert(files: Map[String, Array[Byte]]): (Vector[ThemeDefinition], Vector[String]) =
    val read = files.toVector.filter((name, _) => name.toLowerCase.matches(".*\\.(xml|icls)")).sortBy(_._1).flatMap(
      (name, bytes) => scheme(bytes).map(name -> _)
    )
    // What a scheme leaves out comes from its parent, and in the end from the two schemes that every JetBrains IDE has.
    def whole(scheme: Scheme, depth: Int = 0): Map[String, String] =
      val parent = read.map(_._2).find(other => other.name.equalsIgnoreCase(scheme.parent) && !(other eq scheme))
      parent.filter(_ => depth < 5).map(whole(_, depth + 1)).getOrElse(if scheme.dark then darkCode else lightCode) ++
        scheme.colours
    val schemes = read.map((path, scheme) => path -> scheme.copy(colours = whole(scheme)))
    val notes = mutable.LinkedHashSet.empty[String]
    var used = Set.empty[String]
    val made = files.toVector.filter(_._1.toLowerCase.endsWith(".theme.json")).sortBy(_._1).flatMap { (path, bytes) =>
      Try(JsonParser.parseString(String(bytes, UTF_8)).getAsJsonObject).toOption.map { json =>
        val linked = text(json, "editorScheme").flatMap(link =>
          schemes.find((path, _) => ("/" + path).endsWith("/" + link.stripPrefix("/"))).orElse(schemes.find(
            _._2.name.equalsIgnoreCase(link)
          ))
        )
        linked.foreach((name, _) => used += name)
        val isDark = Option(
          json.get("dark")
        ).flatMap(value => Try(value.getAsBoolean).toOption).orElse(linked.map(_._2.dark)).getOrElse(false)
        val flat = colours(json)
        build(
          text(json, "name").getOrElse(path.split('/').last.stripSuffix(".theme.json")),
          isDark,
          interface.flatMap((key, names) => names.flatMap(flat.get).headOption.map(key -> _)).toMap,
          linked.map(_._2).orElse(Some(Scheme("", "", (if isDark then darkCode else lightCode)))),
          notes
        )
      }
    }
    // A scheme without a window theme: the window is made to fit the editor.
    val alone = schemes.filterNot((name, _) => used(name)).filter((path, _) =>
      read.exists((other, scheme) => other == path && scheme.colours.nonEmpty)
    ).map { (_, scheme) =>
      val code = Color.web(scheme.colours("background"))
      val away = if scheme.dark then Color.WHITE else Color.BLACK
      build(
        scheme.name,
        scheme.dark,
        Map(
          "background" -> Theme.hex(code.interpolate(away, .08)),
          "panel" -> Theme.hex(code.interpolate(away, .04)),
          "text" -> scheme.colours.getOrElse("codeText", if scheme.dark then "#dddddd" else "#1a1a1a"),
          "accent" -> scheme.colours.getOrElse(
            "keyword",
            scheme.colours.getOrElse("call", if scheme.dark then "#4a88c7" else "#2675bf")
          )
        ),
        Some(scheme),
        notes
      )
    }
    (unique(made ++ alone), notes.toVector)

  private def unique(themes: Vector[ThemeDefinition]): Vector[ThemeDefinition] =
    themes.foldLeft(Vector.empty[ThemeDefinition])((done, theme) =>
      done :+ theme.copy(id =
        (Iterator(theme.id) ++ Iterator.from(2).map(n => s"${theme.id}-$n")).find(id => !done.exists(_.id == id)).get
      )
    )

  private def build(
    name: String,
    isDark: Boolean,
    found: Map[String, String],
    scheme: Option[Scheme],
    notes: mutable.Set[String]
  ): ThemeDefinition =
    val start = (if isDark then dark else light) ++ found
    val code = scheme.flatMap(_.colours.get("background")).getOrElse(start("code"))
    val end = if isDark then Color.WHITE else Color.BLACK
    def readable(key: String, against: String, ratio: Double, towards: Color): String =
      val from = Color.web(start(key))
      val fixed = Iterator.tabulate(21)(step => from.interpolate(towards, step / 20.0)).find(Theme.contrast(
        _,
        Color.web(against)
      ) >= ratio).getOrElse(towards)
      if Theme.hex(fixed) != Theme.hex(from) && found.contains(key) then
        notes += s"$name: the ${
            if key == "muted" then "secondary text" else key
          } colour was changed a little so that it can be read."
      Theme.hex(fixed)
    val background = start("background")
    val codeEnd = if Theme.luminance(Color.web(code)) > .4 then Color.BLACK else Color.WHITE
    ThemeDefinition(
      JetBrainsImport.slug(name).stripSuffix("-jb"),
      name.trim.take(60),
      if isDark then "dark" else "light",
      background,
      start("panel"),
      readable("text", background, 4.6, end),
      readable("muted", background, 3.1, end),
      readable("accent", code, 3.1, codeEnd),
      code,
      scheme.fold(Map.empty[String, String])(_.colours.filter((key, _) => ThemeDefinition.codeColours.contains(key)))
    )

  private def text(json: JsonObject, key: String): Option[String] =
    Option(json.get(key)).filter(value => value.isJsonPrimitive).map(_.getAsString)

  /** All colours of the `ui` part by their full names. Names from `colors` are followed. */
  private def colours(json: JsonObject): Map[String, String] =
    val named = Option(json.get("colors")).filter(_.isJsonObject).map(_.getAsJsonObject.entrySet().asScala.collect {
      case entry if entry.getValue.isJsonPrimitive => entry.getKey -> entry.getValue.getAsString
    }.toMap).getOrElse(Map.empty)
    def colour(value: String, depth: Int = 0): Option[String] =
      if value.startsWith("#") then hex(value.drop(1))
      else if depth > 5 then None else named.get(value).flatMap(colour(_, depth + 1))
    val result = mutable.LinkedHashMap.empty[String, String]
    def walk(prefix: String, element: JsonElement, depth: Int): Unit =
      if element.isJsonPrimitive then colour(element.getAsString).foreach(result(prefix) = _)
      else if element.isJsonObject && depth < 12 then
        element.getAsJsonObject.entrySet().asScala.foreach { entry =>
          // One value for every system, or for the one that is meant for the rest.
          val name = if entry.getKey.startsWith("os.") then prefix
          else if prefix.isEmpty then entry.getKey else prefix + "." + entry.getKey
          if !entry.getKey.startsWith("os.") || entry.getKey == "os.default" || !result.contains(prefix) then
            walk(name, entry.getValue, depth + 1)
        }
    Option(json.get("ui")).foreach(walk("", _, 0))
    result.toMap

  /** #RGB, #RRGGBB, #RRGGBBAA, or a number that lost its first zeros. Transparency is dropped when it is slight,
    * otherwise the colour is not used.
    */
  private[forge] def hex(value: String): Option[String] =
    val digits = value.trim.toLowerCase
    if !digits.matches("[0-9a-f]{1,8}") then None
    else if digits.length == 8 then Option.when(Integer.parseInt(digits.drop(6), 16) > 150)("#" + digits.take(6))
    else if digits.length == 3 && value.length == 3 then Some("#" + digits.flatMap(char => s"$char$char"))
    else Some("#" + ("0" * (6 - digits.length).max(0)) + digits.takeRight(6))
  private def plainHex(value: String): Option[String] =
    val digits = value.trim.toLowerCase.stripPrefix("#")
    Option.when(digits.matches("[0-9a-f]{1,8}"))("#" + ("0" * (6 - digits.length).max(0)) + digits.take(6))

  private def scheme(bytes: Array[Byte]): Option[Scheme] =
    JetBrainsImport.document(bytes).filter(_.getTagName == "scheme").map { root =>
      import JetBrainsImport.{all, option}
      val table = all(root, "attributes").flatMap(all(_, "option")).map(o => o.getAttribute("name") -> o).toMap
      def attribute(name: String, part: String, depth: Int = 0): Option[String] = table.get(name).flatMap { element =>
        all(element, "value").headOption.flatMap(option(_, part)).flatMap(plainHex)
          .orElse(Option(
            element.getAttribute("baseAttributes")
          ).filter(base => base.nonEmpty && depth < 5).flatMap(attribute(_, part, depth + 1)))
      }
      val found =
        attributes.flatMap((key, names) => names.flatMap(attribute(_, "FOREGROUND")).headOption.map(key -> _)).toMap ++
          attribute("TEXT", "FOREGROUND").map("codeText" -> _) ++ attribute("TEXT", "BACKGROUND").map("background" -> _)
      Scheme(
        Option(root.getAttribute("name")).filter(_.nonEmpty).getOrElse("Imported").stripPrefix("_@user_"),
        root.getAttribute("parent_scheme"),
        found
      )
    }

/** Live templates become snippets with fields. */
object JetBrainsTemplates:
  private val contexts: Vector[(String, Language)] = Vector(
    "KOTLIN" -> Language.Kotlin,
    "JAVA" -> Language.Java,
    "GO" -> Language.Go,
    "CSHARP" -> Language.CSharp,
    "PYTHON" -> Language.Python,
    "RUST" -> Language.Rust,
    "SWIFT" -> Language.Swift,
    "OC" -> Language.Cpp,
    "CPP" -> Language.Cpp,
    "C++" -> Language.Cpp
  )

  /** JAVA_CODE is Java, JAVA_SCRIPT is not. Languages that aivrelon knows only as text give Text. */
  private[forge] def language(context: String): Option[Language] =
    val name = context.toUpperCase
    if name == "OTHER" then None
    else if name.startsWith("JAVA_SCRIPT") || name.startsWith("JAVASCRIPT") then Some(Language.JavaScript)
    else
      Some(contexts.collectFirst {
        case (prefix, language) if name == prefix || name.startsWith(prefix + "_") || name.startsWith(prefix + ".") =>
          language
      }.getOrElse(Language.Text))

  def convert(
    files: Map[String, Array[Byte]],
    xml: Array[Byte] => Option[Element]
  ): (Vector[PluginSnippet], Vector[String]) =
    import JetBrainsImport.all
    val notes = mutable.LinkedHashSet.empty[String]
    val sets = files.toVector.filter(_._1.toLowerCase.endsWith(".xml")).sortBy(_._1).flatMap((_, bytes) =>
      xml(bytes)
    ).filter(_.getTagName == "templateSet")
    val found = sets.flatMap(all(_, "template")).filter(template =>
      template.getAttribute("name").trim.nonEmpty && template.getAttribute("deactivated") != "true"
    ).flatMap { template =>
      val name = template.getAttribute("name").trim
      val used = all(
        template,
        "context"
      ).flatMap(all(_, "option")).filter(_.getAttribute("value") == "true").map(_.getAttribute("name"))
      val languages = if used.isEmpty || used.exists(language(_).isEmpty) then Language.values.toVector
      else used.flatMap(language).distinct
      var text = template.getAttribute("value")
      val fields =
        all(template, "variable").filter(v => SnippetField.valid(v.getAttribute("name"))).flatMap { variable =>
          val key = variable.getAttribute("name")
          val fallback =
            literal(variable.getAttribute("defaultValue")).orElse(literal(variable.getAttribute("expression")))
          if fallback.isEmpty && variable.getAttribute("expression").nonEmpty then
            notes +=
              "Some fields were filled in by IntelliJ itself, for example with the name of a class. Here you type them."
          val value = fallback.getOrElse("")
          // Never asked for and known already: it is simply part of the text.
          if variable.getAttribute("alwaysStopAt") == "false" && fallback.exists(_.nonEmpty) then
            text = text.replace("$" + key + "$", value.replace("$", "$$"))
            None
          else Some(SnippetField(key, value))
        }.distinctBy(_.name)
      if text.contains("$SELECTION$") then
        notes += "Templates that surround the selection insert their text around an empty place."
      text = text.replace("$SELECTION$", if text.contains("$END$") then "" else "$END$")
      // Names without a variable are fields as well; the marks need at least one field to be understood.
      val missing = "\\$([A-Za-z_][A-Za-z0-9_]*)\\$".r.findAllMatchIn(text).map(_.group(1)).filter(key =>
        key != "END" && !fields.exists(_.name == key)
      ).distinct.map(SnippetField(_, "")).toVector
      val places = (fields.filter(field => text.contains("$" + field.name + "$")) ++ missing).take(30)
      val plain = if places.isEmpty then text.replace("$END$", "").replace("$$", "$") else text
      Option.when(plain.trim.nonEmpty && plain.length <= 20000 && name.length <= 60)(
        PluginSnippet(name, languages, plain, places, template.getAttribute("description").trim.take(300))
      )
    }
    (found, notes.toVector)

  /** "text" in quotes is a value; anything else is a function of IntelliJ. */
  private def literal(expression: String): Option[String] =
    "^\\s*\"([^\"\\\\]*+(?:\\\\.[^\"\\\\]*+)*+)\"\\s*$".r.findFirstMatchIn(expression).map(_.group(1).replace(
      "\\\"",
      "\""
    ).replace("\\\\", "\\"))

/** External tools: a program with arguments. */
object JetBrainsTools:
  private val macros = Vector(
    "$FilePath$" -> "${file}",
    "$FileName$" -> "${fileName}",
    "$ProjectFileDir$" -> "${project}",
    "$ContentRoot$" -> "${project}",
    "$SelectedText$" -> "${selection}"
  )
  def convert(files: Map[String, Array[Byte]], xml: Array[Byte] => Option[Element]): Vector[PluginCommand] =
    import JetBrainsImport.{all, option}
    var ids = Set.empty[String]
    files.toVector.filter(
      _._1.toLowerCase.endsWith(".xml")
    ).sortBy(_._1).flatMap((_, bytes) => xml(bytes)).filter(_.getTagName == "toolSet").flatMap(all(_, "tool")).flatMap {
      tool =>
        val name = tool.getAttribute("name").trim.take(60)
        val exec = all(tool, "exec").headOption
        val program = exec.flatMap(option(_, "COMMAND")).getOrElse("").trim
        val line = macros.foldLeft(exec.flatMap(option(_, "PARAMETERS")).getOrElse(""))((text, pair) =>
          text.replace(pair._1, pair._2)
        )
        // A macro that has no counterpart would reach the program as it is, so such a tool stays behind.
        val arguments = if line.isBlank then Some(Seq.empty) else Try(CommandLine.arguments(line)).toOption
        val unknown = "\\$[A-Za-z]+\\$".r.findFirstIn(program + line).nonEmpty
        Option.when(name.nonEmpty && program.nonEmpty && !unknown && arguments.nonEmpty) {
          val base = JetBrainsImport.slug(name).stripSuffix("-jb")
          val id = (Iterator(base) ++ Iterator.from(2).map(n => s"$base-$n")).find(!ids(_)).get
          ids += id
          PluginCommand(id, name, Set("search"), None, PluginAction.Run(program +: arguments.get.toVector))
        }
    }
