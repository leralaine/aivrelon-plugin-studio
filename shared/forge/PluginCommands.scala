package forge

import java.nio.file.Path
import java.util.regex.Matcher
import javafx.scene.input.{KeyCharacterCombination, KeyCode, KeyCodeCombination, KeyCombination}
import scala.util.Try

/** What the editor offers a command at the moment it is started. */
case class PluginContext(
    selection: String,
    file: Option[String],
    path: Option[Path],
    saved: Boolean,
    editable: Boolean,
    language: String,
    project: Option[Path],
    aiOn: Boolean,
    aiReadsCode: Boolean
)

/** A command with every ${…} replaced. */
enum PluginCall:
  case Ask(text: String)
  case Insert(text: String)
  case Run(command: Vector[String], directory: Path)
  case Script

object PluginCall:
  private val placeholder = "\\$\\{([^}]*)}".r

  private def texts(action: PluginAction): Vector[String] = action match
    case PluginAction.Ask(text) => Vector(text)
    case PluginAction.Insert(text) => Vector(text)
    case PluginAction.Run(command) => command
    case PluginAction.Script => Vector.empty

  private def names(action: PluginAction): Vector[String] =
    texts(action).flatMap(placeholder.findAllMatchIn(_).map(_.group(1))).distinct

  /** Questions the user answers first, in the order they appear. */
  def questions(action: PluginAction): Vector[String] =
    names(action).filter(_.startsWith("input:")).map(_.stripPrefix("input:").trim).distinct

  /** Why the command cannot run now, in words that say what to do. */
  def blocked(action: PluginAction, context: PluginContext): Option[String] =
    val used = names(action).toSet
    val needsFile = used("file") || used("fileName") || used("language")
    val first = action match
      case PluginAction.Ask(_) if !context.aiOn => Some("turn on AI Assistant in Modules & Settings first")
      case PluginAction.Ask(_) if used("selection") && !context.aiReadsCode => Some("allow code access in AI Access first")
      case PluginAction.Insert(_) if !context.editable => Some("open a file first")
      case _ => None
    first
      .orElse(Option.when(needsFile && context.file.isEmpty)("open a file first"))
      .orElse(Option.when(used("project") && context.project.isEmpty)("open a project first"))
      .orElse(action match
        // An empty selection is fine when inserting: the text simply goes to the cursor.
        case PluginAction.Insert(_) => None
        case PluginAction.Run(_) if used("file") && context.path.isEmpty => Some("open a project first")
        case PluginAction.Run(_) if used("file") && !context.saved => Some("save the file first, the program reads it from disk")
        case _ => Option.when(used("selection") && context.selection.isBlank)("select some code first"))

  /** One pass, so text that comes from a file or an answer is never treated as a placeholder. */
  def fill(action: PluginAction, context: PluginContext, answers: Map[String, String]): PluginCall =
    // Programs need real paths. The AI and the document get short names that do not reveal folders of this computer.
    val full = action.isInstanceOf[PluginAction.Run]
    def value(name: String): String = name match
      case "selection" => context.selection
      case "file" => (if full then context.path.map(_.toString) else context.file.map(_.replace('\\', '/'))).getOrElse("")
      case "fileName" => context.file.fold("")(_.replace('\\', '/').split('/').last)
      case "language" => context.language
      case "project" => context.project.fold("")(root => if full then root.toString else Option(root.getFileName).fold("")(_.toString))
      case question => answers.getOrElse(question.stripPrefix("input:").trim, "")
    def filled(text: String): String = placeholder.replaceAllIn(text, found => Matcher.quoteReplacement(value(found.group(1))))
    action match
      case PluginAction.Ask(text) => Ask(filled(text))
      case PluginAction.Insert(text) => Insert(filled(text))
      case PluginAction.Script => Script
      case PluginAction.Run(command) =>
        Run(command.map(filled), context.project.getOrElse(Path.of(System.getProperty("user.home"))))

object PluginShortcut:
  /** Keys of aivrelon itself and of ordinary text editing. */
  private val taken = (AppMenu.keys ++ Vector("Shortcut+Y", "Shortcut+Q", "Shortcut+H", "Ctrl+Space"))
    .map(keys => normal(KeyCombination.valueOf(keys))).toSet

  /** The same keys give the same value, however they were written. */
  def normal(keys: KeyCombination): (String, Set[String]) =
    val main = keys match
      case code: KeyCodeCombination => code.getCode.getName
      case char: KeyCharacterCombination => char.getCharacter
      case other => other.getName
    val down = KeyCombination.ModifierValue.DOWN
    val held = Vector("shift" -> keys.getShift, "alt" -> keys.getAlt, "ctrl" -> keys.getControl, "meta" -> keys.getMeta,
      (if PlatformTools.mac then "meta" else "ctrl") -> keys.getShortcut).collect { case (name, `down`) => name }.toSet
    (main.toUpperCase, held)

  /** Shift alone would take a capital letter away from typing. */
  def valid(text: String): Boolean = text.contains("+") && Try(KeyCombination.valueOf(text)).toOption.exists { keys =>
    val function = keys match
      case code: KeyCodeCombination => code.getCode.isFunctionKey
      case _ => false
    function || normal(keys)._2.exists(_ != "shift")
  }

  def reserved(keys: KeyCombination): Boolean = taken(normal(keys))

case class ActiveCommand(plugin: PluginManifest, command: PluginCommand, icon: Option[Path], keys: Option[KeyCombination]):
  def title: String = command.title
  def hint: String = title + keys.fold("")(" · " + _.getDisplayText) + "\n" + plugin.name
case class ActiveTheme(key: String, title: String, theme: ThemeDefinition)

/** Everything that the switched-on plugins add. */
case class ActivePlugins(
    commands: Vector[ActiveCommand],
    snippets: Vector[(PluginManifest, PluginSnippet)],
    themes: Vector[ActiveTheme],
    /** Plugin id to messages about shortcuts that were left out. */
    conflicts: Map[String, Vector[String]]
):
  def in(place: String): Vector[ActiveCommand] = commands.filter(_.command.show(place))
  def find(text: String): Vector[ActiveCommand] =
    val words = text.toLowerCase.split("\\s+").filter(_.nonEmpty)
    if words.isEmpty then Vector.empty
    else in("search").filter(c => words.forall((c.title + " " + c.plugin.name).toLowerCase.contains(_)))
  def completions(language: Language, prefix: String): Vector[Completion] =
    snippets.collect { case (plugin, snippet) if snippet.languages.contains(language) && (snippet.name.toLowerCase.startsWith(prefix.trim.toLowerCase) || CompletionEngine.rank(snippet.name, prefix.trim).contains(CompletionEngine.guess)) =>
      Completion(snippet.name, snippet.text, if snippet.description.isEmpty then plugin.name else snippet.description, snippet.fields)
    }

object ActivePlugins:
  val none: ActivePlugins = ActivePlugins(Vector.empty, Vector.empty, Vector.empty, Map.empty)
  val themePrefix = "plugin:"

  def from(plugins: Vector[InstalledPlugin]): ActivePlugins =
    val on = plugins.collect { case InstalledPlugin(_, dir, Some(manifest), PluginState.On) => (dir, manifest) }
    var used = Map.empty[(String, Set[String]), String]
    var conflicts = Map.empty[String, Vector[String]]
    val commands = for (dir, plugin) <- on; command <- plugin.commands yield
      val keys = command.shortcut.map(KeyCombination.valueOf).filter { keys =>
        val owner = if PluginShortcut.reserved(keys) then Some("aivrelon") else used.get(PluginShortcut.normal(keys))
        owner.foreach(name => conflicts += plugin.id ->
          (conflicts.getOrElse(plugin.id, Vector.empty) :+ s"${keys.getDisplayText} for \"${command.title}\" is off: $name already uses it."))
        if owner.isEmpty then used += PluginShortcut.normal(keys) -> plugin.name
        owner.isEmpty
      }
      ActiveCommand(plugin, command, plugin.icon.map(dir.resolve), keys)
    ActivePlugins(commands, on.flatMap((_, plugin) => plugin.snippets.map(plugin -> _)),
      on.flatMap((_, plugin) => plugin.themes.map(theme => ActiveTheme(s"$themePrefix${plugin.id}/${theme.id}", s"${theme.name} · ${plugin.name}", theme))),
      conflicts)
