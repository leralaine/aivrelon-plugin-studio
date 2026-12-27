package studio

import forge.*
import forge.Ui.*
import java.nio.file.{Files, Path}
import java.util.prefs.Preferences
import javafx.animation.{KeyFrame, Timeline}
import javafx.application.Platform
import javafx.collections.FXCollections
import javafx.geometry.{Insets, Orientation, Pos}
import javafx.scene.{Node, Scene}
import javafx.scene.control.*
import javafx.scene.input.{KeyCode, KeyCodeCombination, KeyCombination, KeyEvent}
import javafx.scene.layout.*
import javafx.stage.{DirectoryChooser, FileChooser, Stage}
import javafx.util.Duration
import org.fxmisc.flowless.VirtualizedScrollPane
import org.fxmisc.richtext.{CodeArea, LineNumberFactory}
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}

final class StudioWindow(stage: Stage, home: Path = Workspace.home, requests: PluginTry = PluginTry.default,
                         prefs: Preferences = Preferences.userRoot().node("aivrelon-plugin-studio")):
  private val root = BorderPane()
  private val ui = Ui(() => root)
  private val launcher = Launcher(requests, () => Option(prefs.get("aivrelon", null)).map(Path.of(_)).filter(Files.isRegularFile(_)))
  private val status = label("Ready", "muted small")
  private val log = javafx.scene.control.TextArea()
  private var journal = Option.empty[Journal]
  private val heartbeat = javafx.animation.Timeline(javafx.animation.KeyFrame(javafx.util.Duration.seconds(1), _ => beat()))
  private val plugins = ListView[Path]()
  private val center = StackPane()

  // The open plugin
  private var project = Option.empty[Workspace]
  private var opened = Option.empty[String]
  /** What the open file had on disk when it was read or saved last. */
  private var onDisk = ""
  private var stamp = 0
  private var live = false
  private var report = Option.empty[PluginCheck.Report]
  private var undo = Vector.empty[FileChange]
  private var earlier = Vector.empty[String]
  private var request = Option.empty[AiRequest]
  private var listing = false

  private val area = CodeArea()
  private val title = label("", "window-title")
  private val files = ListView[String]()
  private val result = TextArea()
  private val verdict = label("Not checked yet", "row-title")
  private val fix = button("Fix with AI", "primary-button")(send("Fix the problems from the last check.", project))
  private val checkButton = button("Check")(check())
  private val tryButton = button("Try in aivrelon", "primary-button")(tryOut())
  private val packButton = button("Pack…")(pack())
  private val undoButton = button("Undo AI change")(undoChanges())
  private val chat = VBox(8)
  private val chatScroll = ScrollPane(chat)
  private val ask = TextArea()
  private val idea = TextArea()
  private val providers = FXCollections.observableArrayList[Ai]()
  private val provider = javafx.beans.property.SimpleObjectProperty[Ai](Ai.programs.head)
  /** Programs that are not on this computer. */
  private var missing = Set.empty[Ai]
  private val secrets = Secrets.system(prefs)
  private val busy = javafx.beans.property.SimpleBooleanProperty(false)
  private val checking = javafx.beans.property.SimpleBooleanProperty(false)
  private val clock = Timeline(KeyFrame(Duration.seconds(1), _ => watch()))

  private def say(text: String): Unit = status.setText(text)

  private def note(line: String): Unit = log.appendText(java.time.LocalTime.now().format(java.time.format.DateTimeFormatter.ofPattern("HH:mm:ss")) + "  " + line + "\n")
  private def beat(): Unit = journal.foreach { now =>
    now.take().foreach(note)
    say(now.status)
  }
  private def finished(outcome: String): Unit =
    heartbeat.stop()
    journal.foreach(_.take().foreach(note))
    journal = None
    note(outcome)
  private def fail(headline: String, text: String): Unit = ui.error(headline, text, stage)

  // Window

  def show(): Unit =
    root.getStyleClass.addAll("root", "app-root", "studio")
    root.setLeft(side())
    root.setCenter(center)
    log.setEditable(false)
    log.setWrapText(true)
    log.setPrefRowCount(5)
    log.setMinHeight(96)
    log.setAccessibleText("What the AI is doing")
    log.visibleProperty().bind(log.textProperty().isNotEmpty)
    log.managedProperty().bind(log.visibleProperty())
    val hide = button("Hide log")(log.clear())
    hide.visibleProperty().bind(log.visibleProperty().and(busy.not))
    hide.managedProperty().bind(hide.visibleProperty())
    heartbeat.setCycleCount(javafx.animation.Animation.INDEFINITE)
    val bar = row(status, space(), hide)
    bar.getStyleClass.add("window-footer")
    root.setBottom(VBox(log, bar))
    val screen = javafx.stage.Screen.getPrimary.getVisualBounds
    val scene = Scene(root, 1240.0.min(screen.getWidth - 40), 800.0.min(screen.getHeight - 40))
    scene.getStylesheets.addAll(StudioWindow.styles*)
    scene.getAccelerators.put(KeyCodeCombination(KeyCode.S, KeyCombination.SHORTCUT_DOWN), () => if save() then project.foreach(_ => say("Saved")))
    stage.setScene(scene)
    stage.setTitle("aivrelon Plugin Studio")
    stage.setMinWidth(980)
    stage.setMinHeight(620)
    stage.getIcons.add(javafx.scene.image.Image(getClass.getResourceAsStream("/icon.png")))
    stage.setOnCloseRequest(event => if !save() then event.consume())
    build()
    applyTheme()
    start()
    refreshPlugins()
    findProviders()
    stage.show()
    // Without it macOS takes every button for disabled.
    scala.util.Try(forge.MacAccessibility.install())
    clock.setCycleCount(javafx.animation.Animation.INDEFINITE)
    clock.play()

  def close(): Unit =
    clock.stop()
    request.foreach(_.cancel())

  private def applyTheme(): Unit =
    val name = prefs.get("theme", "System")
    val palette = Theme.palettes(if Theme.palettes.contains(name) then name else if SystemTheme.isDark() then "Graphite" else "Light")
    val style = Theme.Tokens(palette, "#9b8afb", .75, 1).style("13")
    ui.roots.foreach { target =>
      target.getStyleClass.removeIf(_.startsWith("theme-"))
      target.getStyleClass.add(if palette.light then "theme-light" else "theme-dark")
      target.setStyle(style)
    }

  private def side(): Node =
    val icon = javafx.scene.image.ImageView(javafx.scene.image.Image(getClass.getResourceAsStream("/icon.png"), 64, 64, true, true))
    icon.setFitWidth(32)
    icon.setFitHeight(32)
    val create = button("New plugin", "primary-button")(if save() then start())
    create.setMaxWidth(Double.MaxValue)
    val open = button("Open folder…")(chooseFolder())
    open.setMaxWidth(Double.MaxValue)
    plugins.setPlaceholder(label("Your plugins appear here", "muted small wrap"))
    plugins.setAccessibleText("Your plugins")
    plugins.setCellFactory(_ => new ListCell[Path]:
      override protected def updateItem(item: Path, empty: Boolean): Unit =
        super.updateItem(item, empty)
        setText(if empty || item == null then null else item.getFileName.toString)
        setTooltip(if empty || item == null then null else Tooltip(item.toString)))
    plugins.getSelectionModel.selectedItemProperty().addListener((_, _, chosen) =>
      if !listing && chosen != null && !project.exists(_.folder == chosen) then
        Platform.runLater(() => if save() then openPlugin(Workspace(chosen)) else refreshPlugins()))
    VBox.setVgrow(plugins, Priority.ALWAYS)
    val themes = ComboBox[String](FXCollections.observableArrayList(("System" +: Theme.palettes.keys.toVector.sorted)*))
    themes.setValue(prefs.get("theme", "System"))
    themes.setMaxWidth(Double.MaxValue)
    themes.setAccessibleText("Theme")
    themes.setOnAction(_ =>
      prefs.put("theme", themes.getValue)
      applyTheme())
    val box = VBox(12, row(icon, label("Plugin Studio", "section-title")), create, open, label("Plugins", "field-label"), plugins, field("Theme", themes))
    box.getStyleClass.addAll("studio-side", "glass-panel")
    box

  private val aiDialog = AiDialog(ui, stage, secrets, () => Ai.load(prefs), (servers, chosen) =>
    Ai.save(prefs, servers)
    val next = chosen.getOrElse(provider.get)
    fillProviders(next.title))

  private def providerBox(): HBox =
    val box = ComboBox[Ai](providers)
    def cell(short: Boolean) = new ListCell[Ai]:
      override protected def updateItem(item: Ai, empty: Boolean): Unit =
        super.updateItem(item, empty)
        setText(if empty || item == null then null else if missing(item) && !short then item.title + "  · not installed" else item.title)
    box.setCellFactory(_ => cell(short = false))
    box.setButtonCell(cell(short = true))
    box.valueProperty().bindBidirectional(provider)
    box.disableProperty().bind(busy)
    box.setAccessibleText("AI")
    val own = iconButton("Add your own AI", "plus")(aiDialog.open(Option(provider.get).collect { case server: Ai.Server => server }))
    own.disableProperty().bind(busy)
    val both = row(box, own)
    both.setSpacing(4)
    both

  private def fillProviders(name: String): Unit =
    val all = Ai.programs ++ Ai.load(prefs)
    val next = all.find(_.title == name).getOrElse(all.head)
    if providers.asScala.toVector != all then providers.setAll(all*)
    provider.set(next)

  /** All three programs are always there, so nobody has to guess what Studio can work with. */
  private def findProviders(): Unit =
    provider.addListener((_, before, chosen) =>
      if chosen != null && chosen != before then
        prefs.put("provider", chosen.title)
        chosen match
          case Ai.Program(kind) if missing(chosen) => say(Ai.install(kind))
          case _ => say(s"${chosen.title} answers from now on"))
    val saved = prefs.get("provider", "")
    fillProviders(saved)
    InBackground(Ai.programs.filterNot(Ai.installed).toSet)(_.foreach { absent =>
      missing = absent.toSet[Ai]
      providers.setAll((Ai.programs ++ Ai.load(prefs))*)
      // Without a choice of the person the first program that is here answers.
      fillProviders(if saved.nonEmpty then saved else Ai.programs.find(program => !absent(program)).fold("")(_.title))
      if saved.isEmpty && absent.size == Ai.programs.size then say("Install Codex, Kimi or Claude Code, or add your own AI with +, to create plugins from words.")
    })

  // Start page

  private lazy val startPage: Node =
    idea.setPromptText("For example: a panel that shows how many words the file has and changes while I type")
    idea.setWrapText(true)
    idea.setPrefRowCount(4)
    idea.setAccessibleText("Your idea")
    val create = button("Create with AI", "primary-button")(send(idea.getText, None))
    create.disableProperty().bind(busy.or(idea.textProperty().isEmpty).or(provider.isNull))
    val stop = button("Stop")(request.foreach(_.cancel()))
    stop.visibleProperty().bind(busy)
    val ai = VBox(10, label("Describe your plugin", "section-title"), label("The AI writes it, you look at it before anything is saved.", "muted small wrap"), idea,
      row(create, stop, space(), providerBox()))
    ai.getStyleClass.add("card")
    val cards = FlowPane(12, 12)
    Kit.examples.foreach { example =>
      val use = button("Use this")(createFrom(example.id)(Kit.addExample(example.id, _)))
      val card = VBox(6, row(label(example.name, "row-title"), space(), label(example.level, "muted small")), label(example.description, "small wrap soft"), space(), use)
      VBox.setVgrow(card.getChildren.get(2), Priority.ALWAYS)
      card.getStyleClass.add("card")
      card.setPrefWidth(270)
      card.setPrefHeight(140)
      cards.getChildren.add(card)
    }
    val empty = button("Start with a simple plugin")(createFrom("my-plugin")(Kit.addStarter))
    val choose = button("Choose its source code…")(choosePort())
    choose.disableProperty().bind(busy)
    val port = VBox(10, label("Port a JetBrains plugin", "section-title"),
      label("Themes and templates come over by themselves, actions and simple panels are rewritten by the AI. You see what is possible before anything starts.", "muted small wrap"), row(choose))
    port.getStyleClass.add("card")
    val content = VBox(18, label("What should your plugin do?", "window-title"), ai, port, label("Or start from an example", "section-title"), cards,
      label("Or from almost nothing", "section-title"), row(empty, label("One command that asks your AI about the selected code.", "muted small")))
    content.setMaxWidth(860)
    content.getStyleClass.add("page")
    val scroll = ScrollPane(StackPane(content))
    scroll.setFitToWidth(true)
    scroll

  private def start(): Unit =
    project = None
    opened = None
    undo = Vector.empty
    live = false
    listing = true
    plugins.getSelectionModel.clearSelection()
    listing = false
    center.getChildren.setAll(startPage)

  private def createFrom(id: String)(fill: Path => Unit): Unit = if !busy.get then
    Try(Workspace.create(home, id)(fill)) match
      case Success(created) => openPlugin(created)
      case Failure(error) => fail("Cannot create the plugin", InBackground.message(error))

  private def chooseFolder(): Unit = if save() then
    val chooser = DirectoryChooser()
    chooser.setTitle("Choose a folder with plugin.json")
    Option(chooser.showDialog(stage)).map(_.toPath.toAbsolutePath.normalize).foreach { folder =>
      if !Files.isRegularFile(folder.resolve(PluginManifest.fileName)) then fail("This is not a plugin", "There is no plugin.json in this folder.")
      else
        val others = remembered.filterNot(_ == folder)
        if folder.getParent != home then prefs.put("opened", (folder +: others).take(10).mkString("\n").take(Preferences.MAX_VALUE_LENGTH))
        openPlugin(Workspace(folder))
    }
  private def remembered: Vector[Path] = prefs.get("opened", "").linesIterator.toVector.flatMap(line => Try(Path.of(line)).toOption)
    .filter(folder => folder.isAbsolute && Files.isRegularFile(folder.resolve(PluginManifest.fileName)))

  // A plugin of a JetBrains IDE

  private def choosePort(): Unit =
    val chooser = DirectoryChooser()
    chooser.setTitle("Choose the folder with the source code of a JetBrains plugin")
    Option(chooser.showDialog(stage)).foreach(folder => portFrom(folder.toPath))
  private[studio] def portFrom(folder: Path): Unit =
    say("Reading the plugin…")
    InBackground(Porting.read(folder)) {
      case Failure(error) =>
        say("Nothing was ported")
        fail("Cannot read this plugin", InBackground.message(error))
      case Success(source) =>
        say("Ready")
        if project.isEmpty then askPort(source)
    }

  /** The whole report first. The code goes to the AI only after the button that says so. */
  private def askPort(source: PortSource): Unit =
    val kind = Option(provider.get)
    val refusal = source.refusal.orElse(Option.when(kind.isEmpty)("No AI was found on this computer, so its code cannot be rewritten."))
    val parts = label(if source.report.parts.isEmpty then source.report.text + "\nNothing here can come over to aivrelon." else source.report.text, "wrap soft")
    val content = VBox(10, parts)
    val wish = TextArea()
    refusal match
      case Some(reason) => content.getChildren.add(label(reason, "wrap"))
      case None =>
        val size = source.sources.map(_._2.length).sum
        content.getChildren.add(label(s"${source.sources.size} files, ${(size / 1000).max(1)} thousand characters, will go to ${kind.get.place}:", "wrap"))
        val names = ListView[String](FXCollections.observableArrayList(source.sources.map(_._1)*))
        names.setAccessibleText("Files for the AI")
        names.setPrefHeight(110)
        names.setMinHeight(80)
        content.getChildren.add(names)
        if source.omitted.nonEmpty then content.getChildren.add(label(s"${source.omitted.size} more files do not fit. What depends on them may be left out.", "muted small wrap"))
        wish.setPromptText("What matters to you? For example: only the action that sorts lines. You can leave it empty.")
        wish.setAccessibleText("What matters to you")
        wish.setWrapText(true)
        wish.setPrefRowCount(2)
        wish.setMinHeight(54)
        content.getChildren.add(wish)
    val scroll = ScrollPane(content)
    scroll.setFitToWidth(true)
    scroll.setPrefViewportHeight(400)
    val rewrite = ButtonType("Port with " + kind.fold("AI")(_.title), ButtonBar.ButtonData.OK_DONE)
    val plain = ButtonType(if refusal.isEmpty then "Without AI" else "Create", if refusal.isEmpty then ButtonBar.ButtonData.OTHER else ButtonBar.ButtonData.OK_DONE)
    val buttons = Vector(if refusal.isEmpty || source.report.manifest.nonEmpty then ButtonType.CANCEL else ButtonType.CLOSE) ++
      Option.when(source.report.manifest.nonEmpty)(plain) ++ Option.when(refusal.isEmpty)(rewrite)
    val chosen = ui.dialog("Port a JetBrains plugin", source.report.name, scroll, 620, stage, buttons*).showAndWait().orElse(ButtonType.CANCEL)
    if chosen == plain then createFrom(source.id) { folder =>
      JetBrainsImport.make(source.report, folder)
      Kit.addRules(folder)
      Porting.remember(folder, source.report)
    }
    else if chosen == rewrite then
      send("Port this JetBrains plugin to aivrelon." + (if wish.getText.isBlank then "" else "\n" + wish.getText.trim), None, Some(source))

  private def refreshPlugins(): Unit =
    val found = (Workspace.list(home) ++ remembered).distinct
    listing = true
    if found != plugins.getItems.asScala.toVector then plugins.getItems.setAll(found*)
    project match
      case Some(open) => plugins.getSelectionModel.select(open.folder)
      case None => plugins.getSelectionModel.clearSelection()
    listing = false

  // Plugin page

  private lazy val pluginPage = BorderPane()
  private def build(): Unit =
    area.setParagraphGraphicFactory(LineNumberFactory.get(area))
    area.getStyleClass.add("code-area")
    area.addEventHandler(KeyEvent.KEY_PRESSED, event => if event.getCode == KeyCode.TAB && !event.isShortcutDown && area.isEditable then
      area.replaceSelection("  ")
      event.consume())
    val editor = VBox(VirtualizedScrollPane(area))
    VBox.setVgrow(editor.getChildren.get(0), Priority.ALWAYS)
    editor.getStyleClass.add("editor-shell")
    files.setAccessibleText("Files")
    files.getSelectionModel.selectedItemProperty().addListener((_, _, name) =>
      if !listing && name != null && !opened.contains(name) then Platform.runLater(() => if save() then openFile(name) else selectFile()))
    val add = button("Add file…", "link-button")(addFile())
    val remove = button("Delete", "link-button")(deleteFile())
    val left = VBox(6, files, row(add, remove))
    VBox.setVgrow(files, Priority.ALWAYS)
    left.setPadding(Insets(10, 6, 10, 10))
    left.setMinWidth(150)

    chatScroll.setFitToWidth(true)
    chat.getStyleClass.add("chat-messages")
    VBox.setVgrow(chatScroll, Priority.ALWAYS)
    ask.setPromptText("What should change?")
    ask.setWrapText(true)
    ask.setPrefRowCount(3)
    ask.setMinHeight(64)
    ask.setAccessibleText("Request to the AI")
    ask.addEventFilter(KeyEvent.KEY_PRESSED, event => if event.getCode == KeyCode.ENTER && !event.isShiftDown then
      event.consume()
      if !busy.get && ask.getText.trim.nonEmpty then sendTyped())
    val go = button("Send", "primary-button")(sendTyped())
    go.disableProperty().bind(busy.or(ask.textProperty().isEmpty).or(provider.isNull))
    val stop = button("Stop")(request.foreach(_.cancel()))
    stop.visibleProperty().bind(busy)
    stop.managedProperty().bind(busy)
    val note = label("", "muted small wrap")
    note.textProperty().bind(javafx.beans.binding.Bindings.createStringBinding(() =>
      if provider.get == null then "" else s"Your request and the files of this plugin go to ${provider.get.place}.", provider))
    undoButton.visibleProperty().set(false)
    undoButton.managedProperty().bind(undoButton.visibleProperty())
    val right = VBox(8, paneHeader("AI", providerBox()), chatScroll, undoButton, ask, row(go, stop), note)
    right.setPadding(Insets(6, 12, 10, 10))
    right.setMinWidth(250)

    result.setEditable(false)
    result.setWrapText(true)
    result.getStyleClass.add("code-output")
    VBox.setVgrow(result, Priority.ALWAYS)
    fix.disableProperty().bind(busy.or(provider.isNull))
    val bottom = VBox(6, row(verdict, space(), fix), result)
    bottom.setPadding(Insets(8, 12, 10, 12))
    bottom.setMinHeight(90)

    val middle = SplitPane(editor, bottom)
    middle.setOrientation(Orientation.VERTICAL)
    middle.setDividerPositions(.7)
    val split = SplitPane(left, middle, right)
    split.setDividerPositions(.17, .70)
    SplitPane.setResizableWithParent(left, false)
    SplitPane.setResizableWithParent(right, false)
    checkButton.disableProperty().bind(checking)
    packButton.disableProperty().bind(checking)
    val head = row(title, iconButton("Show the folder", "folder")(showFolder()), space(), checkButton, packButton, tryButton)
    head.setPadding(Insets(12, 16, 8, 16))
    pluginPage.setTop(head)
    pluginPage.setCenter(split)

  private def openPlugin(chosen: Workspace): Unit =
    project = Some(chosen)
    opened = None
    live = false
    undo = Vector.empty
    undoButton.setVisible(false)
    earlier = Vector.empty
    chat.getChildren.clear()
    stamp = chosen.stamp
    center.getChildren.setAll(pluginPage)
    title.setText(chosen.name)
    showReport(None)
    refreshPlugins()
    openFile(PluginManifest.fileName)
    say(chosen.folder.toString)

  private def openFile(name: String): Unit = project.foreach { open =>
    opened = Some(name)
    open.read(name) match
      case Right(text) =>
        onDisk = text
        area.replaceText(text)
        area.setEditable(!Kit.rules(name))
        if Kit.rules(name) then say(name + " belongs to aivrelon and stays as it is")
      case Left(reason) =>
        onDisk = ""
        area.replaceText(reason)
        area.setEditable(false)
    area.getUndoManager.forgetHistory()
    area.moveTo(0)
    area.requestFollowCaret()
    refreshFiles()
  }
  private def refreshFiles(): Unit = project.foreach { open =>
    listing = true
    val found = open.files
    if found != files.getItems.asScala.toVector then files.getItems.setAll(found*)
    listing = false
    selectFile()
  }
  private def selectFile(): Unit =
    listing = true
    opened.foreach(files.getSelectionModel.select(_))
    listing = false

  private def edited: Boolean = project.nonEmpty && opened.nonEmpty && area.isEditable && area.getText != onDisk

  /** Saves the open file. False when the user has to look at something first. */
  private def save(): Boolean = (project, opened) match
    case (Some(open), Some(name)) if edited =>
      val now = open.read(name).toOption
      // Another program changed the file while it was edited here.
      if now.exists(_ != onDisk) && !now.contains(area.getText) &&
        !ui.confirm(s"Replace the newer $name?", "Another program changed this file while you edited it. Your version will replace it.", "Replace", stage, danger = true) then false
      else open.write(name, area.getText) match
        case Right(_) =>
          onDisk = area.getText
          title.setText(open.name)
          refreshFiles()
          true
        case Left(reason) =>
          fail("The file was not saved", reason)
          false
    case _ => true

  private def addFile(): Unit = for
    open <- project if save()
    name <- ui.prompt("Add a file", "main.py", "Add")
  do
    if open.locate(name).exists(Files.exists(_)) then fail("Cannot add this file", s"\"$name\" exists already.")
    else open.write(name, "") match
      case Right(_) => openFile(name)
      case Left(reason) => fail("Cannot add this file", reason)

  private def deleteFile(): Unit = for open <- project; name <- opened do
    if name == PluginManifest.fileName || Kit.rules(name) then say(name + " is needed and stays")
    else if ui.confirm(s"Delete $name?", "The file will be deleted from the plugin folder.", "Delete", stage, danger = true) then
      open.delete(name).left.foreach(reason => fail("The file was not deleted", reason))
      openFile(PluginManifest.fileName)

  private def showFolder(): Unit = project.foreach { open =>
    val program = if PlatformTools.mac then "/usr/bin/open" else if PlatformTools.windows then "explorer.exe" else "xdg-open"
    Try(ProcessBuilder(program, open.folder.toString).start()).failed.foreach(error => fail("Cannot open the folder", InBackground.message(error)))
  }

  /** Notices changes from here and from other programs, and keeps the plugin in aivrelon fresh after "Try". */
  private def watch(): Unit = project.foreach { open =>
    InBackground(open.stamp)(_.foreach { now =>
      if project.contains(open) && now != stamp then
        stamp = now
        refreshFiles()
        title.setText(open.name)
        opened.filter(_ => !edited).foreach(name => if open.read(name).toOption.exists(_ != area.getText) then openFile(name))
        if live then
          open.manifest match
            case Right(manifest) =>
              requests.request(manifest.id, open.folder)
              say("Sent the new version to aivrelon")
            case Left(_) => say("aivrelon keeps the last version: plugin.json has mistakes now")
    })
  }

  // Check, try, pack

  private def showReport(shown: Option[PluginCheck.Report]): Unit =
    report = shown
    result.setText(shown.fold("Check reads plugin.json, runs the script with a sample file on this computer and presses every button of the panel once.")(_.toString))
    result.positionCaret(0)
    verdict.setText(shown.fold("Not checked yet")(r => if r.ok then "✓  The plugin works" else "The plugin has a problem"))
    fix.setVisible(shown.exists(!_.ok))

  private def check(): Unit = for open <- project if !checking.get && save() do
    checking.set(true)
    verdict.setText("Checking…")
    InBackground(PluginCheck(open.folder)) { outcome =>
      checking.set(false)
      if project.contains(open) then showReport(Some(outcome.fold(error => PluginCheck.Report(false, Vector(InBackground.message(error))), identity)))
    }

  private def tryOut(): Unit = for open <- project if save() do open.manifest match
    case Left(problems) => showReport(Some(PluginCheck.Report(false, "plugin.json has mistakes:" +: problems.map("  " + _))))
    case Right(manifest) =>
      launcher.program.orElse(chooseAivrelon()).foreach { program =>
        InBackground {
          requests.request(manifest.id, open.folder)
          launcher.open(program)
        } {
          case Failure(error) => fail("Cannot open aivrelon", InBackground.message(error))
          case Success(_) =>
            live = true
            say("aivrelon asks you to confirm the plugin the first time. After that every save updates it there.")
            val patience = javafx.animation.PauseTransition(Duration.seconds(20))
            // A question may not open while an animation is being finished.
            patience.setOnFinished(_ => if requests.waiting(manifest.id) then Platform.runLater: () =>
              if ui.confirm("aivrelon did not take the plugin", s"This aivrelon may be older than plugins, or it did not start:\n$program\nUpdate it, or choose another one.", "Choose another…", stage) then
                chooseAivrelon().foreach(_ => tryOut()))
            patience.play()
        }
      }

  private def chooseAivrelon(): Option[Path] =
    val chooser = FileChooser()
    chooser.setTitle("Where is aivrelon?")
    chooser.getExtensionFilters.add(if PlatformTools.mac then FileChooser.ExtensionFilter("aivrelon", "*.app") else FileChooser.ExtensionFilter("aivrelon", "aivrelon.exe"))
    val found = Option(chooser.showOpenDialog(stage)).flatMap(file => Launcher.fromChoice(file.toPath))
    found.foreach(program => prefs.put("aivrelon", program.toString))
    found

  private def pack(): Unit = for open <- project if save() do open.manifest match
    case Left(problems) => showReport(Some(PluginCheck.Report(false, "plugin.json has mistakes:" +: problems.map("  " + _))))
    case Right(manifest) if Porting.reminder(open.folder).forall(text => ui.confirm("Pack a ported plugin?", text, "Pack", stage)) =>
      val chooser = FileChooser()
      chooser.setTitle("Save the plugin as one file")
      chooser.setInitialFileName(s"${manifest.id}-${manifest.version}.aivplugin")
      chooser.getExtensionFilters.add(FileChooser.ExtensionFilter("aivrelon plugin", "*.aivplugin"))
      Option(chooser.showSaveDialog(stage)).foreach(file => packTo(open, file.toPath))
    case _ => ()
  private[studio] def packTo(open: Workspace, target: Path): Unit =
    InBackground(open.pack(target)) {
      case Success(Right(_)) => say("Packed: " + target)
      case Success(Left(reason)) => fail("The plugin was not packed", reason)
      case Failure(error) => fail("The plugin was not packed", InBackground.message(error))
    }

  // AI

  private def sendTyped(): Unit =
    val text = ask.getText.trim
    ask.clear()
    send(text, project)

  private def bubble(who: String, text: String, style: String): Unit =
    val content = Label(text)
    content.setWrapText(true)
    content.setMinHeight(Region.USE_PREF_SIZE)
    content.getStyleClass.add("chat-text")
    val box = VBox(4, label(who, "chat-role"), content)
    box.getStyleClass.addAll("chat-bubble", style)
    chat.getChildren.add(box)
    Platform.runLater(() => chatScroll.setVvalue(1))

  private def send(text: String, target: Option[Workspace], port: Option[PortSource] = None): Unit =
    if text.trim.nonEmpty && !busy.get && provider.get != null && save() then
      val kind = provider.get
      if target.nonEmpty then bubble("YOU", text, "user")
      val prompt = Assistant.prompt(text.trim, target, if target.isEmpty then Vector.empty else earlier, report.filter(r => target.nonEmpty && !r.ok).map(_.toString), port)
      busy.set(true)
      val followed = Journal(kind.title, prompt.length)
      journal = Some(followed)
      log.clear()
      heartbeat.playFromStart()
      beat()
      Ai.ask(kind, prompt, secrets, followed.heard) match
        case Left(reason) => answered(Left(reason), text, target, kind, port)
        case Right(started) =>
          request = Some(started)
          started.result.whenComplete((result, error) => Platform.runLater(() => answered(
            if error != null then Left(Ai.refusal(kind, InBackground.message(error)))
            else if result.cancelled then Left("Stopped.")
            else if result.timedOut then Left(kind.title + " said nothing for twenty minutes, so it was stopped.")
            else if result.exitCode != 0 || result.stdout.trim.isEmpty then Left(Ai.refusal(kind, result.combinedOutput))
            else Assistant.parse(result.stdout, target).flatMap(answer => port.fold(Right(answer))(Porting.merge(answer, _))), text, target, kind, port)))

  private def answered(outcome: Either[String, Answer], text: String, target: Option[Workspace], kind: Ai, port: Option[PortSource]): Unit =
    busy.set(false)
    request = None
    finished(outcome.fold(_.linesIterator.nextOption().getOrElse(""), answer => s"${kind.title} answered with ${answer.changes.size} files."))
    if target == project then
      outcome match
        case Left(reason) =>
          say(reason.linesIterator.nextOption().getOrElse(""))
          if target.isEmpty then (if reason != "Stopped." then fail(if port.isEmpty then "There is no plugin yet" else "Nothing was ported", reason)) else bubble("STUDIO", reason, "error")
        case Right(answer) =>
          say(kind.title + " answered")
          if target.nonEmpty then
            earlier :+= text
            bubble(kind.title.toUpperCase, if answer.text.isEmpty then "Done." else answer.text, "assistant")
          if answer.changes.nonEmpty then
            if review(answer) then apply(answer, text, target, kind, port)
            else if target.nonEmpty then bubble("STUDIO", "The changes were not saved.", "system")
    else say("The answer came after you left that plugin, so it was not used.")

  /** Shows every change before anything is written. */
  private def review(answer: Answer): Boolean =
    val view = DiffView()
    val list = ListView[FileChange]()
    list.getItems.setAll(answer.changes*)
    list.setCellFactory(_ => new ListCell[FileChange]:
      override protected def updateItem(item: FileChange, empty: Boolean): Unit =
        super.updateItem(item, empty)
        setText(if empty || item == null then null else item.name + (if item.after.isEmpty then "  · delete" else if item.before.isEmpty then "  · new" else "")))
    list.getSelectionModel.selectedItemProperty().addListener((_, _, item) => if item != null then view.show(item.diff))
    list.getSelectionModel.select(0)
    list.setPrefSize(190, 330)
    list.setMinWidth(190)
    view.pane.setPrefSize(560, 330)
    HBox.setHgrow(view.pane, Priority.ALWAYS)
    val script = answer.changes.exists(change => change.after.nonEmpty && change.name != PluginManifest.fileName)
    val content = VBox(10)
    if answer.text.nonEmpty then content.getChildren.add(label(answer.text.take(1200), "wrap soft"))
    content.getChildren.add(HBox(10, list, view.pane))
    if script then content.getChildren.add(label("After saving, the check runs the plugin's script on this computer.", "muted small wrap"))
    val ok = ButtonType("Save and check", ButtonBar.ButtonData.OK_DONE)
    val dialog = ui.dialog("AI", "Save these changes?", content, 800, stage, ButtonType.CANCEL, ok)
    dialog.showAndWait().orElse(ButtonType.CANCEL) == ok

  private def apply(answer: Answer, text: String, target: Option[Workspace], kind: Ai, port: Option[PortSource]): Unit =
    val done = target match
      case Some(open) =>
        // The files may have changed while the question was open.
        if edited || answer.changes.exists(change => open.read(change.name).toOption != change.before) then
          Left("A file changed in the meantime, so nothing was saved. Ask again.")
        else write(open, answer.changes).map(_ => open)
      case None =>
        val id = answer.changes.find(_.name == PluginManifest.fileName).flatMap(_.after)
          .flatMap("\"id\"\\s*:\\s*\"([a-z0-9][a-z0-9-]{0,62})\"".r.findFirstMatchIn(_).map(_.group(1))).getOrElse("my-plugin")
        Try(Workspace.create(home, id) { folder =>
          Kit.addRules(folder)
          port.foreach(source => Porting.remember(folder, source.report))
          write(Workspace(folder), answer.changes).left.foreach(reason => throw IllegalStateException(reason))
        }).toEither.left.map(InBackground.message)
    done match
      case Left(reason) => fail("Nothing was saved", reason)
      case Right(open) =>
        if target.isEmpty then
          openPlugin(open)
          bubble("YOU", text, "user")
          bubble(kind.title.toUpperCase, answer.text, "assistant")
          earlier = Vector(text)
          if port.isEmpty then idea.clear()
        else
          undo = answer.changes
          undoButton.setVisible(true)
          openFile(opened.filter(open.files.contains).getOrElse(PluginManifest.fileName))
          title.setText(open.name)
        check()

  /** All or nothing: when one file fails, the ones before it return. */
  private def write(open: Workspace, changes: Vector[FileChange]): Either[String, Unit] =
    def put(name: String, text: Option[String]) = text.fold(open.delete(name))(open.write(name, _))
    val written = scala.collection.mutable.ArrayBuffer.empty[FileChange]
    changes.iterator.map { change =>
      written += change
      put(change.name, change.after)
    }.collectFirst { case Left(reason) => reason } match
      case None => Right(())
      case Some(reason) =>
        written.foreach(change => put(change.name, change.before))
        Left(reason)

  private def undoChanges(): Unit = for open <- project if save() do
    if undo.exists(change => open.read(change.name).toOption != change.after) then
      if ui.confirm("Undo the AI change?", "You changed these files after the AI did. Your edits in them will be lost too.", "Undo", stage, danger = true) then revert(open)
    else revert(open)
  private def revert(open: Workspace): Unit =
    write(open, undo.map(change => FileChange(change.name, open.read(change.name).toOption, change.before))) match
      case Left(reason) => fail("Nothing was undone", reason)
      case Right(_) =>
        undo = Vector.empty
        undoButton.setVisible(false)
        title.setText(open.name)
        openFile(opened.filter(open.files.contains).getOrElse(PluginManifest.fileName))
        bubble("STUDIO", "The last AI change was undone.", "system")
        showReport(None)

object StudioWindow:
  /** The look of aivrelon plus a few rules of Studio. Windows has no Menlo. */
  def styles: Vector[String] = Vector("/styles.css", "/studio.css").map { name =>
    val css = String(getClass.getResourceAsStream(name).readAllBytes(), "UTF-8")
    val fitting = if PlatformTools.windows then css.replace("\"Menlo\"", "\"Consolas\"") else if PlatformTools.linux then css.replace("\"Menlo\"", "\"Monospaced\"") else css
    "data:text/css;charset=UTF-8;base64," + java.util.Base64.getEncoder.encodeToString(fitting.getBytes("UTF-8"))
  }
