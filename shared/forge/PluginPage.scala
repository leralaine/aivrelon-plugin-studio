package forge

import java.nio.file.{Files, Path}
import javafx.geometry.Pos
import javafx.scene.Node
import javafx.scene.control.*
import javafx.scene.input.{KeyCombination, TransferMode}
import javafx.scene.layout.*
import javafx.stage.{DirectoryChooser, FileChooser, Window}
import scala.util.{Failure, Success}

/** Settings → Plugins: install, switch, inspect and remove. */
/** `changed` receives the plugins every time they were read again.
  * `trouble` tells why a script was switched off. `release` ends a plugin whose folder is about to change; it is called in the background.
  * `resting` starts the plugins with full access that were left out of a careful start.
  */
final class PluginPage(ui: Ui, store: PluginStore, status: String => Unit, changed: Vector[InstalledPlugin] => Unit,
                       trouble: String => Option[String], release: String => Unit,
                       resting: () => Option[() => Unit] = () => None):
  import Ui.*
  private val cards = VBox(8)
  private var owner: () => Window = () => null

  def build(window: () => Window): Node =
    owner = window
    val install = button("Install file…", "primary-button")(chooseFile())
    val folder = button("Install folder…")(chooseFolder())
    val github = button("From GitHub…")(chooseRepository())
    val catalog = button("Catalog…")(showCatalog())
    val open = button("Show folder")(showFolder())
    val refresh = iconButton("Read the plugins folder again", "refresh")(reload())
    val header = VBox(2, label("Plugins", "section-title"),
      label("Add buttons, AI requests, snippets and themes. You can also drop an .aivplugin file, a plugin folder or a plugin of a JetBrains IDE here.", "muted small wrap"))
    val box = VBox(14, header, row(install, folder, github, catalog, open, space(), refresh), cards)
    box.setOnDragOver(event =>
      if event.getDragboard.hasFiles && event.getDragboard.getFiles.size == 1 then event.acceptTransferModes(TransferMode.COPY)
      event.consume())
    box.setOnDragDropped(event =>
      val files = event.getDragboard.getFiles
      val accepted = files.size == 1
      event.setDropCompleted(accepted)
      event.consume()
      if accepted then
        val path = files.get(0).toPath
        javafx.application.Platform.runLater(() => prepare(path)))
    InBackground(store.recover())(_ => reload())
    box

  def reload(): Unit = InBackground(store.list) {
    case Success(plugins) =>
      changed(plugins)
      val conflicts = ActivePlugins.from(plugins).conflicts
      val rest = resting().toVector.map { start =>
        val box = VBox(8, label("Plugins with full access are resting", "row-title"),
          label("aivrelon did not finish its last start while they were starting. If you know which one is to blame, switch it off or remove it first.", "small wrap"),
          button("Start them now") { start(); reload() })
        box.getStyleClass.add("card")
        box
      }
      cards.getChildren.setAll((rest ++ (if plugins.isEmpty then Vector(empty) else plugins.map(p => card(p, conflicts.getOrElse(p.folder, Vector.empty)))))*)
    case Failure(error) => cards.getChildren.setAll(label("Cannot read the plugins folder: " + InBackground.message(error), "danger-text wrap"))
  }

  private def empty: Node =
    val box = VBox(4, label("No plugins yet", "row-title"), label("Installed plugins appear here.", "muted small"))
    box.getStyleClass.add("card")
    box

  private def card(plugin: InstalledPlugin, conflicts: Vector[String]): Node =
    val remove = button("Remove", "danger-button")(askRemove(plugin))
    val box = plugin.manifest match
      case None =>
        val problems = plugin.state match
          case PluginState.Broken(found) => found
          case _ => Vector.empty
        VBox(6, row(label(plugin.folder, "row-title"), space(), label("Not working", "danger-text small"), remove),
          label(PluginPage.problems(problems), "small wrap danger-text"))
      case Some(manifest) =>
        val title = VBox(2, label(manifest.name, "row-title"),
          label(PluginPage.details(manifest), "muted small"))
        val switch: Node = plugin.state match
          case PluginState.NeedsApproval => button("Review and turn on…")(approve(plugin, manifest))
          case state =>
            val check = CheckBox("On")
            check.setSelected(state == PluginState.On)
            check.setAccessibleText(manifest.name + " is on")
            check.setOnAction(_ =>
              store.turn(manifest.id, check.isSelected)
              status(manifest.name + (if check.isSelected then " is on" else " is off"))
              reload())
            check
        val text = Vector(manifest.description).filter(_.nonEmpty).map(label(_, "small wrap"))
        val notes = Vector(PluginPage.abilities(manifest)).filter(_.nonEmpty) ++ PluginPage.commands(manifest)
        val warnings = conflicts ++ trouble(manifest.id).map("Switched off after a problem. " + _)
        // Only plugins that came from a repository can be updated from it.
        val update = PluginSource.readRecord(plugin.dir).toVector.map(_ => button("Update")(updateFrom(plugin)))
        VBox(((row((Vector(title, space(), switch) ++ update :+ remove)*) +: text) ++ notes.map(label(_, "muted small wrap")) ++ warnings.map(label(_, "small wrap danger-text")))*)
    box.setSpacing(6)
    box.getStyleClass.add("card")
    box

  private def chooseFile(): Unit =
    val chooser = FileChooser()
    chooser.setTitle("Choose a plugin")
    chooser.getExtensionFilters.addAll(FileChooser.ExtensionFilter("Plugins", "*.aivplugin", "*.zip", "*.jar", "*.icls", "*.json", "*.xml"),
      FileChooser.ExtensionFilter("aivrelon plugin", "*.aivplugin"), FileChooser.ExtensionFilter("JetBrains plugin, theme or templates", "*.zip", "*.jar", "*.icls", "*.json", "*.xml"))
    Option(chooser.showOpenDialog(owner())).foreach(file => prepare(file.toPath))

  /** A plugin file that aivrelon was started with. It is checked and asked about like a chosen one. */
  def offer(file: Path): Unit = prepare(file)

  private def chooseFolder(): Unit =
    val chooser = DirectoryChooser()
    chooser.setTitle("Choose a folder with plugin.json")
    Option(chooser.showDialog(owner())).foreach(folder => prepare(folder.toPath))

  /** Asks for the address of a plugin repository, the ref and the way to fetch it. */
  private def chooseRepository(): Unit =
    val repository = TextField()
    repository.setPromptText("https://github.com/owner/aivrelon-plugin-name")
    val ref = TextField()
    ref.setPromptText("v1.0.0")
    val method = ChoiceBox[String]()
    method.getItems.addAll(PluginSource.methods*)
    method.setValue("archive")
    val form = VBox(8, label("Repository on GitHub", "small"), repository, label("Tag, branch or commit", "small"), ref,
      label("How to get it: the archive needs no git, git needs git installed", "small"), method)
    val install = ButtonType("Install", ButtonBar.ButtonData.OK_DONE)
    val dialog = ui.dialog("Install from GitHub", "Install a plugin from its repository", form, 480, owner(), ButtonType.CANCEL, install)
    if dialog.showAndWait().orElse(ButtonType.CANCEL) == install then installFrom(repository.getText, ref.getText, method.getValue, updating = false)

  /** The plugins recommended in the catalog. Each one installs from its repository, as the user asked. */
  private def showCatalog(): Unit =
    InBackground(PluginRepositories.catalog(store.root.resolve("catalog.json"))) {
      case Failure(error) => ui.error("Cannot read the catalog", InBackground.message(error), owner())
      case Success(Left(message)) => ui.error("Cannot read the catalog", message, owner())
      case Success(Right((entries, saved))) =>
        val rows = entries.map { entry =>
          val text = VBox(2, label(entry.name, "row-title"), label(entry.description, "muted small wrap"), label(entry.repository + " · " + entry.ref, "muted small"))
          VBox(6, row(text, space(), button("Install")(installFrom(entry.repository, entry.ref, "archive", updating = false))), Separator())
        }
        val notes = Vector(label("Showing the saved list: the network is not available.", "muted small wrap")).filter(_ => saved)
        val content = VBox(10, (notes ++ (if rows.isEmpty then Vector(label("The catalog is empty.", "muted")) else rows))*)
        ui.dialog("Catalog", "Plugins recommended by aivrelon", scrolled(content), 560, owner(), ButtonType.CLOSE).showAndWait()
    }

  /** Gets a plugin from its repository, checks it and builds it. Then the user is asked as for any other plugin. */
  private def installFrom(repository: String, ref: String, method: String, updating: Boolean): Unit =
    status("Fetching " + repository.trim)
    InBackground {
      val staging = Files.createTempDirectory("aivrelon-repo-")
      try
        val commit = if method == "git" then PluginRepositories.fetchGit(repository, ref.trim, staging) else PluginRepositories.fetchArchive(repository, ref.trim, staging)
        val code = staging.resolve("code")
        val manifest = PluginManifest.read(code).fold(problems => throw PluginError(problems), identity)
        PluginRepositories.checkRepository(manifest, repository).left.foreach(problems => throw PluginError(problems))
        PluginRepositories.finish(code, manifest, PluginSource.system).left.foreach(problems => throw PluginError(problems))
        // An update that has the same version and the same commit changes nothing.
        val installed = store.root.resolve(manifest.id)
        val unchanged = updating && PluginManifest.read(installed).toOption.exists(_.version == manifest.version) &&
          (commit.isEmpty || PluginSource.readRecord(installed).flatMap(_.commit) == commit)
        if unchanged then None
        else
          PluginSource.writeRecord(code, SourceRecord(PluginSource.normalize(repository).get, ref.trim, method, commit))
          Some(store.prepare(code))
      finally PluginRepositories.deleteTree(staging)
    } {
      case Failure(error: PluginError) =>
        status("Plugin was not installed")
        ui.error("This plugin has mistakes", PluginPage.problems(error.problems), owner())
      case Failure(error) =>
        status("Plugin was not installed")
        ui.error("Cannot install from the repository", InBackground.message(error), owner())
      case Success(None) => status("No updates")
      case Success(Some(plugin)) => ask(plugin)
    }

  private def updateFrom(plugin: InstalledPlugin): Unit =
    PluginSource.readRecord(plugin.dir).foreach(record => installFrom(record.repository, record.ref, record.method, updating = true))

  private def showFolder(): Unit =
    InBackground {
      Files.createDirectories(store.root)
      val program = if PlatformTools.mac then "/usr/bin/open" else if PlatformTools.windows then "explorer.exe" else "xdg-open"
      ProcessBuilder(program, store.root.toString).start()
    } {
      case Failure(error) => ui.error("Cannot open the plugins folder", store.root.toString + "\n" + InBackground.message(error), owner())
      case _ => ()
    }

  private[forge] def prepare(source: Path): Unit =
    status("Checking " + source.getFileName)
    InBackground(JetBrainsImport.recognizes(source)) { found =>
      if found.getOrElse(false) then port(source) else prepareOwn(source)
    }

  /** A plugin of a JetBrains IDE: what can come over is made into a plugin of ours, and the user sees the whole report before anything is installed. */
  private def port(source: Path): Unit =
    InBackground {
      val report = JetBrainsImport.read(source)
      val folder = Files.createTempDirectory("aivrelon-port-")
      try
        JetBrainsImport.make(report, folder)
        report -> Option.when(report.manifest.nonEmpty)(store.prepare(folder))
      finally
        Files.deleteIfExists(folder.resolve(PluginManifest.fileName))
        Files.deleteIfExists(folder)
    } {
      case Failure(error) =>
        status("Plugin was not installed")
        ui.error("Cannot read this plugin", InBackground.message(error), owner())
      case Success((report, None)) =>
        status("Nothing of this plugin can come over by itself")
        val dialog = ui.dialog("Plugin", if report.parts.isEmpty then "This is not a plugin that aivrelon knows" else "Nothing comes over by itself",
          scrolled(label(if report.parts.isEmpty then "There are no themes, templates or actions in this file." else report.text, "wrap soft")), 520, owner(), ButtonType.CLOSE)
        dialog.show()
      case Success((report, Some(plugin))) => ask(plugin, Some(report))
    }
  private def scrolled(content: Node): ScrollPane =
    val scroll = ScrollPane(content)
    scroll.setFitToWidth(true)
    scroll.setPrefViewportHeight(260)
    scroll

  /** A piece of window and code in the colours of a theme. */
  private def preview(theme: ThemeDefinition): Node =
    val tokens = Theme.Tokens(Theme.custom(theme), theme.accent, .75, 1)
    def piece(text: String, colour: String) =
      val l = Label(text)
      l.setStyle(s"-fx-text-fill: $colour; -fx-font-family: \"Monospaced\";")
      l
    def colour(name: String, fallback: String) = theme.code.getOrElse(name, fallback)
    val code = VBox(2, HBox(piece("class ", colour("keyword", theme.accent)), piece("Shop", colour("type", theme.text)), piece(" {", colour("codeText", theme.text))),
      HBox(piece("  open", colour("call", theme.text)), piece("(", colour("codeText", theme.text)), piece("\"Hi\"", colour("string", theme.muted)), piece(", ", colour("codeText", theme.text)), piece("7", colour("number", theme.accent)), piece(")", colour("codeText", theme.text))),
      HBox(piece("  // done", colour("comment", theme.muted))))
    code.setStyle(s"-fx-background-color: ${theme.codeBackground}; -fx-background-radius: 6; -fx-padding: 8;")
    val name = Label(theme.name)
    name.setStyle(s"-fx-text-fill: ${theme.text}; -fx-font-weight: bold;")
    val box = VBox(6, name, code)
    box.setStyle(tokens.variables + s" -fx-background-color: ${theme.background}; -fx-background-radius: 9; -fx-padding: 10;")
    box

  private def prepareOwn(source: Path): Unit =
    InBackground(store.prepare(source)) {
      case Failure(error: PluginError) =>
        status("Plugin was not installed")
        ui.error("This plugin has mistakes", PluginPage.problems(error.problems), owner())
      case Failure(error) =>
        status("Plugin was not installed")
        ui.error("Cannot read this plugin", InBackground.message(error), owner())
      case Success(plugin) => ask(plugin)
    }

  private var trying = false
  /** Plugin Studio wants to see a plugin at work. The first time and for new permissions the user is asked; later versions replace it quietly. */
  def tryOut(source: Path): Unit =
    InBackground {
      val plugin = store.prepare(source)
      val quiet = store.agreed(plugin.manifest) && plugin.replaces.nonEmpty
      if quiet then
        release(plugin.manifest.id)
        store.install(plugin)
      (plugin, quiet)
    } {
      case Success((plugin, true)) =>
        status(plugin.manifest.name + " updated from Plugin Studio")
        reload()
      case Success((plugin, false)) =>
        // One question at a time, however often the author saves.
        if trying then InBackground(store.discard(plugin))(_ => ())
        else
          trying = true
          try ask(plugin) finally trying = false
      case Failure(error) => status("Plugin Studio: " + InBackground.message(error).linesIterator.nextOption().getOrElse("the plugin cannot be read"))
        reload()
    }

  private def ask(plugin: PreparedPlugin, ported: Option[PortReport] = None): Unit =
    val manifest = plugin.manifest
    val headline = plugin.replaces match
      case None => s"Install ${manifest.name} ${manifest.version}?"
      case Some(old) if old.version == manifest.version => s"Install ${manifest.name} ${manifest.version} again?"
      case Some(old) => s"Replace ${manifest.name} ${old.version} with ${manifest.version}?"
    val extra = ported.toVector.flatMap { report =>
      val themes = manifest.themes.take(6).map(preview)
      Option.when(themes.nonEmpty)(FlowPane(8, 8, themes*)).toVector :+ scrolled(label(report.text, "wrap soft"))
    }
    val agreed = consent(headline, manifest, if plugin.replaces.isEmpty then "Install" else "Replace", extra)
    InBackground {
      if agreed then
        release(manifest.id)
        store.install(plugin)
      else store.discard(plugin)
    } {
      case Failure(error) =>
        status("Plugin was not installed")
        ui.error("Cannot install " + manifest.name, InBackground.message(error), owner())
        reload()
      case Success(_) =>
        status(if agreed then manifest.name + " installed" else "Plugin was not installed")
        reload()
    }

  private def approve(plugin: InstalledPlugin, shown: PluginManifest): Unit =
    // Read again, so the answer is about what is on disk now.
    InBackground(PluginManifest.read(plugin.dir)) {
      case Success(Right(manifest)) if manifest.id == shown.id =>
        if consent(s"Turn on ${manifest.name} ${manifest.version}?", manifest, "Turn on") then
          store.approve(manifest)
          status(manifest.name + " is on")
        reload()
      case _ => reload()
    }

  private def consent(headline: String, manifest: PluginManifest, action: String, extra: Vector[Node] = Vector.empty): Boolean =
    val lines = Vector(label(PluginPage.details(manifest), "muted small")) ++
      Vector(manifest.description).filter(_.nonEmpty).map(label(_, "wrap soft")) ++
      Vector(label(PluginPage.consentText(manifest), "wrap soft")) ++
      PluginPage.warning(manifest).map(label(_, "wrap danger-text")) ++ extra
    val ok = ButtonType(action, ButtonBar.ButtonData.OK_DONE)
    val dialog = ui.dialog("Plugin", headline, VBox(10, lines*), if extra.isEmpty then 480 else 600, owner(), ButtonType.CANCEL, ok)
    dialog.showAndWait().orElse(ButtonType.CANCEL) == ok

  private def askRemove(plugin: InstalledPlugin): Unit =
    val name = plugin.manifest.fold(plugin.folder)(_.name)
    if ui.confirm(s"Remove $name?", "The plugin folder will be deleted from this computer:\n" + plugin.dir, "Remove", owner(), danger = true) then
      InBackground {
        release(plugin.folder)
        store.remove(plugin)
      } { result =>
        result.failed.foreach(error => ui.error("Cannot remove " + name, InBackground.message(error), owner()))
        if result.isSuccess then status(name + " removed")
        reload()
      }

object PluginPage:
  def details(manifest: PluginManifest): String =
    (Vector(manifest.level.title, "version " + manifest.version) ++ Vector(manifest.author).filter(_.nonEmpty).map("by " + _)).mkString(" · ")

  def abilities(manifest: PluginManifest): String =
    def count(size: Int, one: String) = Option.when(size > 0)(s"$size $one${if size == 1 then "" else "s"}")
    val parts = count(manifest.commands.size, "command") ++ count(manifest.snippets.size, "snippet") ++ count(manifest.themes.size, "theme")
    (parts.toVector ++ ordered(manifest).map(_.meaning)).mkString(" · ")

  def commands(manifest: PluginManifest): Option[String] = Option.when(manifest.commands.nonEmpty)(
    manifest.commands.map(c => c.title + c.shortcut.fold("")(keys => s" (${KeyCombination.valueOf(keys).getDisplayText})")).mkString("Commands: ", ", ", ""))

  def consentText(manifest: PluginManifest): String =
    val programs = manifest.commands.collect { case PluginCommand(_, title, _, _, PluginAction.Run(command)) => s"   $title: ${command.mkString(" ")}" }
    val permissions = ordered(manifest)
    if permissions.isEmpty then "It asks for no permissions."
    else "It will be able to:\n" + permissions.map(permission =>
      "•  " + permission.meaning + (if permission == PluginPermission.Run && programs.nonEmpty then programs.mkString("\n", "\n", "") else "")).mkString("\n")

  def warning(manifest: PluginManifest): Option[String] = manifest.level match
    case PluginLevel.Simple => None
    case PluginLevel.Script => Some("This plugin runs its own script with your user rights. aivrelon cannot limit what the script does outside the editor. Continue only if you trust the author.")
    case PluginLevel.FullAccess => Some("This plugin runs inside aivrelon and can do anything that aivrelon can. Continue only if you trust the author.")

  def problems(found: Vector[PluginProblem]): String =
    val shown = found.take(12).map("•  " + _)
    (if found.size > 12 then shown :+ s"…and ${found.size - 12} more" else shown).mkString("\n")

  private def ordered(manifest: PluginManifest): Vector[PluginPermission] = PluginPermission.values.filter(manifest.permissions).toVector
