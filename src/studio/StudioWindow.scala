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
                         prefs: Preferences = Preferences.userRoot().node("aivrelon-plugin-studio"),
                         openProgram: (Launcher, Path) => Unit = _.open(_)):
  import StudioWindow.{Checked, Outgoing, Request}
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
  /** What the open file had on disk when it was read or saved last: as text, and byte for byte. */
  private var onDisk = ""
  private var loaded = Option.empty[Array[Byte]]
  /** What tells an open file that Studio does not show from another one in its place, and why it is not shown. */
  private var unseen = Option.empty[Print]
  private var unshown = Option.empty[String]
  /** The files as the window shows them. */
  private var stamp: Workspace.Stamp = Vector.empty
  private var watching = false
  /** Looks at the disk have numbers, so an older one that ends late changes nothing. */
  private val looks = java.util.concurrent.atomic.AtomicLong()
  private var shownLook = 0L
  /** The plugin that aivrelon keeps fresh. */
  private lazy val updates: Updates = Updates(requests, home.resolve(".tries"), say, () => stopTrying.setVisible(updates.follows.nonEmpty))
  /** Those, with their version, that got a plugin although nobody knows whether they are older ones. */
  private var strangers = Set.empty[(Path, String)]
  /** The last check and the files it was about. */
  private var checked = Option.empty[Checked]
  /** The plugin that wants to be checked again after the check that goes on. */
  private var checkAgain = Option.empty[Workspace]
  private var checkStop = PluginCheck.Stop()
  /** A question about changes is open: a check that waits goes on waiting for the answer. */
  private var reviewing = false
  /** The files are others than those that were checked, although they look the same from outside. */
  private var outdated = false
  /** The programs that the person allowed a check to start, by the folder of the plugin, until Studio closes. */
  private var allowed = Map.empty[Path, Vector[String]]
  private var undo = Vector.empty[Saving.Step]
  private var earlier = Vector.empty[String]
  private var request = Option.empty[AiRequest]
  /** What the AI is working on, from the first look at the files to the end of its answer. */
  private var asking = Option.empty[Request]
  /** Answers that came while another plugin was open, by the folder that they are about; None is the start page. */
  private var kept = Map.empty[Option[Path], Vector[(Answer, Request)]]
  private val keptIdea = VBox(6)
  private var closed = false
  private val drafts = Drafts(home.resolve(".drafts"))
  private var listing = false

  private val area = CodeArea()
  private val title = label("", "window-title")
  private val files = ListView[String]()
  private val result = TextArea()
  private val verdict = label("Not checked yet", "row-title")
  /** Why the result cannot go to the AI. */
  private val unsendable = label("", "muted small wrap")
  private val fix = button("Fix with AI", "primary-button")(fixProblems())
  private val fixLook = button("What Fix sends…", "link-button")(showPrompt(true))
  private val checkButton = button("Check")(check())
  private val tryButton = button("Try in aivrelon", "primary-button")(tryOut())
  private val stopTrying = button("Stop updating")(updates.stop("No more updates. If aivrelon is asking about the plugin now, your answer there decides. Press Try to update it again."))
  private val stopCheck = button("Stop check")(stopChecking())
  /** What a package would leave out is being looked for: one question about it is enough. */
  private val packing = javafx.beans.property.SimpleBooleanProperty(false)
  private val packButton = button("Pack…")(pack())
  private val undoButton = button("Undo AI change")(undoChanges())
  private val chat = VBox(8)
  private val chatScroll = ScrollPane(chat)
  private val ask = TextArea()
  private val withReport = CheckBox("Send the result of the check too")
  private val payload = label("", "muted small wrap")
  private val forget = button("Forget earlier requests", "link-button") {
    earlier = Vector.empty
    showPayload()
    say("The AI will not see your earlier requests")
  }
  private val idea = TextArea()
  private val providers = FXCollections.observableArrayList[Ai]()
  private val provider = javafx.beans.property.SimpleObjectProperty[Ai](Ai.programs.head)
  /** Programs that are not on this computer. */
  private var missing = Set.empty[Ai]
  /** The chosen AI is one of them, so nothing can be sent. */
  private val absent = javafx.beans.property.SimpleBooleanProperty(false)
  private def lookForAi(): Unit = absent.set(provider.get == null || missing(provider.get))
  private def blank(field: TextArea) = javafx.beans.binding.Bindings.createBooleanBinding(() => field.getText.isBlank, field.textProperty)
  private def absentWords: String = provider.get match
    case Ai.Program(kind) => s"${provider.get.title} is not on this computer. ${Ai.install(kind)} Or choose another AI, or add your own with +."
    case _ => "No AI is chosen. Choose one, or add your own with +."
  /** What to do about it, beside the button that cannot be pressed. */
  private def absentNote(): Node =
    val words = label("", "small wrap")
    words.setMinHeight(Region.USE_PREF_SIZE)
    words.textProperty().bind(javafx.beans.binding.Bindings.createStringBinding(() => absentWords, provider))
    HBox.setHgrow(words, Priority.ALWAYS)
    val note = row(words, button("Look again", "link-button")(findPrograms()))
    note.visibleProperty().bind(absent)
    note.managedProperty().bind(absent)
    note
  private val secrets = Secrets.system(prefs)
  private val busy = javafx.beans.property.SimpleBooleanProperty(false)
  private val checking = javafx.beans.property.SimpleBooleanProperty(false)
  /** The answer of the AI is there and is saved as soon as nothing can start it. */
  private val settling = javafx.beans.property.SimpleBooleanProperty(false)
  private val clock = Timeline(KeyFrame(Duration.seconds(1), _ => watch()))

  private def say(text: String): Unit = if text != status.getText then
    status.setText(text)
    status.setAccessibleText("Status: " + text)
    status.notifyAccessibleAttributeChanged(javafx.scene.AccessibleAttribute.TEXT)

  private def note(line: String): Unit = log.appendText(java.time.LocalTime.now().format(java.time.format.DateTimeFormatter.ofPattern("HH:mm:ss")) + "  " + line + "\n")
  private val logShown = javafx.beans.property.SimpleBooleanProperty(true)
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

  /** Escape closes it, and the focus is where it was. */
  private def showStatus(): Unit = if status.getText.nonEmpty then
    val whole = TextArea(status.getText)
    whole.setEditable(false)
    whole.setWrapText(true)
    whole.setPrefRowCount(6)
    whole.setAccessibleText("The whole text")
    val dialog = ui.dialog("Status", "What Studio says", whole, 560, stage, ButtonType.CLOSE)
    dialog.setOnShown(_ => whole.requestFocus())
    dialog.showAndWait()
    status.requestFocus()

  def show(): Unit =
    root.getStyleClass.addAll("root", "app-root", "studio")
    root.setLeft(side())
    root.setCenter(center)
    log.setEditable(false)
    log.setWrapText(true)
    log.setPrefRowCount(4)
    log.setMinHeight(60)
    log.setAccessibleText("What the AI is doing")
    log.visibleProperty().bind(log.textProperty().isNotEmpty.and(logShown))
    log.managedProperty().bind(log.visibleProperty())
    val hide = button("Hide log")(logShown.set(!logShown.get))
    hide.textProperty().bind(javafx.beans.binding.Bindings.when(logShown).`then`("Hide log").otherwise("Show log"))
    hide.visibleProperty().bind(log.textProperty().isNotEmpty)
    hide.managedProperty().bind(hide.visibleProperty())
    heartbeat.setCycleCount(javafx.animation.Animation.INDEFINITE)
    // The AI goes on when the person looks at another plugin, so it can be stopped from everywhere.
    val stop = button("Stop the AI")(stopAi())
    stop.textProperty().bind(javafx.beans.binding.Bindings.when(settling).`then`("Do not save").otherwise("Stop the AI"))
    stop.visibleProperty().bind(busy)
    stop.managedProperty().bind(busy)
    status.setMinWidth(0)
    // Its end may be cut: a screen reader can stand on it and hears all of it, and Enter, Space or a click show it.
    status.setFocusTraversable(true)
    status.setAccessibleHelp("Enter shows the whole text")
    status.setOnMouseClicked(_ => showStatus())
    status.setOnKeyPressed(event => if event.getCode == KeyCode.ENTER || event.getCode == KeyCode.SPACE then
      event.consume()
      showStatus())
    status.setTooltip(Tooltip())
    status.getTooltip.textProperty().bind(status.textProperty())
    val bar = row(status, space(), stop, hide)
    bar.getStyleClass.add("window-footer")
    root.setBottom(VBox(log, bar))
    val screen = javafx.stage.Screen.getPrimary.getVisualBounds
    val scene = Scene(root, 1240.0.min(screen.getWidth - 40), 800.0.min(screen.getHeight - 40))
    scene.getStylesheets.addAll(StudioWindow.styles*)
    scene.getAccelerators.put(KeyCodeCombination(KeyCode.S, KeyCombination.SHORTCUT_DOWN), () => if save() then project.foreach(_ => say("Saved")))
    stage.setScene(scene)
    stage.setTitle("aivrelon Plugin Studio")
    // A window that is larger than the screen hides its buttons.
    stage.setMinWidth(980.0.min(screen.getWidth))
    stage.setMinHeight(620.0.min(screen.getHeight))
    stage.getIcons.add(javafx.scene.image.Image(getClass.getResourceAsStream("/icon.png")))
    stage.setOnCloseRequest(event => if save() then keepDraft() else event.consume())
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
    // The answer to this request will never be seen, so its words are kept.
    asking.foreach(giveBack)
    kept.values.flatten.toVector.reverse.foreach((_, asked) => giveBack(asked))
    closed = true
    keepDraft()
    clock.stop()
    updates.close()
    stopAi()
    stopChecking()

  private def stopAi(): Unit =
    asking.foreach(_.stopped = true)
    request.foreach(_.cancel())
  /** Nothing starts after this, what waited included. A script that hangs would stay after Studio, so the thread that
    * ends it keeps Studio alive until that is done.
    */
  private def stopChecking(): Unit =
    checkAgain = None
    val stop = checkStop
    if checking.get then Threads.lasting("studio-stop-check", () => stop()): Unit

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
        // Fast keys select several plugins before the first one opens: only the one that is still selected does.
        Platform.runLater(() => if plugins.getSelectionModel.getSelectedItem == chosen && !project.exists(_.folder == chosen) then
          if save() then openPlugin(Workspace(chosen)) else refreshPlugins()))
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

  private val aiDialog = AiDialog(ui, stage, secrets, Ai.Registry(prefs, home.resolve(".servers.lock")), chosen =>
    fillProviders(chosen.getOrElse(provider.get).title))

  private def providerBox(): HBox =
    val box = ComboBox[Ai](providers)
    def cell() = new ListCell[Ai]:
      override protected def updateItem(item: Ai, empty: Boolean): Unit =
        super.updateItem(item, empty)
        setText(if empty || item == null then null else if missing(item) then item.title + "  · not installed" else item.title)
    box.setCellFactory(_ => cell())
    box.setButtonCell(cell())
    box.valueProperty().bindBidirectional(provider)
    box.disableProperty().bind(busy)
    box.setAccessibleText("AI")
    val own = iconButton("Add or change your own AI", "plus")(aiDialog.open(Option(provider.get).collect { case server: Ai.Server => server }, box.getScene.getWindow))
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
      lookForAi()
      if chosen != null && chosen != before then
        prefs.put("provider", chosen.title)
        chosen match
          case Ai.Program(kind) if missing(chosen) => say(Ai.install(kind))
          case _ => say(s"${chosen.title} answers from now on"))
    fillProviders(prefs.get("provider", ""))
    findPrograms()
  private def findPrograms(): Unit =
    InBackground(Ai.programs.filterNot(Ai.installed).toSet)(_.foreach { gone =>
      missing = gone.toSet[Ai]
      providers.setAll((Ai.programs ++ Ai.load(prefs))*)
      // Without a choice of the person the first program that is here answers. The choice may be newer than this search.
      val saved = prefs.get("provider", "")
      fillProviders(if saved.nonEmpty then saved else Ai.programs.find(program => !gone(program)).fold("")(_.title))
      lookForAi()
      if saved.isEmpty && gone.size == Ai.programs.size then say("Install Codex, Kimi or Claude Code, or add your own AI with +, to create plugins from words.")
    })

  // Start page

  private lazy val startPage: Node =
    idea.setPromptText("For example: a panel that shows how many words the file has and changes while I type")
    idea.setWrapText(true)
    idea.setPrefRowCount(4)
    idea.setAccessibleText("Your idea")
    idea.setText(drafts.open("idea"))
    val create = button("Create with AI", "primary-button")(send(idea.getText, None))
    create.disableProperty().bind(busy.or(blank(idea)).or(absent))
    val stop = button("Stop")(stopAi())
    stop.visibleProperty().bind(busy)
    val ai = VBox(10, label("Describe your plugin", "section-title"), label("The AI writes it, you look at it before anything is saved.", "muted small wrap"), idea,
      row(create, stop, space(), providerBox()), absentNote(), keptIdea)
    keptIdea.managedProperty().bind(javafx.beans.binding.Bindings.isNotEmpty(keptIdea.getChildren))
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
    leave()
    project = None
    opened = None
    undo = Vector.empty
    listing = true
    plugins.getSelectionModel.clearSelection()
    listing = false
    center.getChildren.setAll(startPage)
    offerKept()

  /** Before another plugin or the start page takes the place of the open one. */
  private def leave(): Unit =
    keepDraft()
    updates.leave()
    stopChecking()

  /** Words that were not sent stay with their plugin, also after Studio was closed. */
  private def keepDraft(): Unit =
    val kept = project.map(open => drafts.keep(Drafts.of(open.folder), ask.getText)).getOrElse(true)
    if !(drafts.keep("idea", idea.getText) && kept) then say("Your words could not be written to the disk: " + home.resolve(".drafts"))

  private def createFrom(id: String)(fill: Path => Unit): Unit = if !busy.get then
    Try(Workspace.create(home, id)(fill)) match
      case Success(created) => openPlugin(created)
      case Failure(error) => fail("Cannot create the plugin", InBackground.message(error))

  private def chooseFolder(): Unit = if save() then
    val chooser = DirectoryChooser()
    chooser.setTitle("Choose a folder with plugin.json")
    Option(chooser.showDialog(stage)).map(_.toPath.toAbsolutePath.normalize).foreach { folder =>
      if !Workspace.isPlugin(folder) then fail("This is not a plugin", "There is no plugin.json in this folder.")
      else
        val others = remembered.filterNot(_ == folder)
        if folder.getParent != home then prefs.put("opened", (folder +: others).take(10).mkString("\n").take(Preferences.MAX_VALUE_LENGTH))
        openPlugin(Workspace(folder))
    }
  private def remembered: Vector[Path] = prefs.get("opened", "").linesIterator.toVector.flatMap(line => Try(Path.of(line)).toOption)
    .filter(folder => folder.isAbsolute && Workspace.isPlugin(folder))

  // A plugin of a JetBrains IDE

  private def choosePort(): Unit =
    val chooser = DirectoryChooser()
    chooser.setTitle("Choose the folder with the source code of a JetBrains plugin")
    Option(chooser.showDialog(stage)).foreach(folder => portFrom(folder.toPath))
  /** Words and modules that were chosen for this source wait here until the plugin is made. */
  private def portDraft(folder: Path): String = "port-" + Drafts.of(folder.toAbsolutePath.normalize)
  private def portModules(folder: Path): String = portDraft(folder) + "-modules"
  private def keepPort(folder: Path, added: Set[String], words: String): Unit =
    // Each in its own file: words may begin with any sign.
    if !(drafts.keep(portDraft(folder), words) && drafts.keep(portModules(folder), added.toVector.sorted.map(java.net.URLEncoder.encode(_, "UTF-8")).mkString("\n"))) then say("Your words could not be written to the disk: " + home.resolve(".drafts"))
  private def keptPort(folder: Path): (Set[String], String) =
    val modules = drafts.open(portModules(folder)).linesIterator.toVector.flatMap(name => Try(java.net.URLDecoder.decode(name, "UTF-8")).toOption)
    (modules.filter(name => Try(Files.isDirectory(folder.resolve(name))).getOrElse(false)).toSet, drafts.open(portDraft(folder)))
  /** The plugin is made, so nothing is kept for another attempt. */
  private def forgetPort(folder: Path): Unit = Vector(portDraft(folder), portModules(folder)).foreach(drafts.forget)
  private[studio] def portFrom(folder: Path): Unit =
    val (added, words) = keptPort(folder)
    portFrom(folder, added, words)
  private[studio] def portFrom(folder: Path, added: Set[String], words: String): Unit =
    say("Reading the plugin…")
    InBackground(Porting.read(folder, added)) {
      case Failure(error) =>
        say("Nothing was ported")
        fail("Cannot read this plugin", InBackground.message(error))
      case Success(source) =>
        say("Ready")
        if project.isEmpty then askPort(source, words)
    }

  /** The whole report first. The code goes to the AI only after the button that says so. */
  private def askPort(source: PortSource, words: String): Unit =
    val refusal = source.refusal
    val parts = label(if source.report.parts.isEmpty then source.report.text + "\nNothing here can come over to aivrelon." else source.report.text, "wrap soft")
    val content = VBox(10, parts)
    val wish = TextArea(words)
    def list(items: Vector[String], what: String): Unit =
      val names = ListView[String](FXCollections.observableArrayList(items*))
      names.setCellFactory(_ => named[String](identity))
      names.setAccessibleText(what)
      names.setPrefHeight(110)
      names.setMinHeight(80)
      content.getChildren.add(names)
    def missed(note: String): Unit = if source.omitted.nonEmpty then
      content.getChildren.add(label(s"${counted(source.omitted.size, "more file")} do not go to the AI. $note", "muted small wrap"))
      list(source.missed, "Files that are left out")
    refusal match
      case Some(reason) =>
        content.getChildren.add(label(reason, "wrap"))
        missed("")
      case None =>
        val size = source.sources.map(_._2.length).sum
        val where = label("", "wrap")
        where.textProperty().bind(javafx.beans.binding.Bindings.createStringBinding(() =>
          s"${counted(source.sources.size, "file")}, ${(size / 1000).max(1)} thousand characters, will go to ${Option(provider.get).fold("the AI")(_.place)}. If a key stands in one of them, it goes too:", provider))
        content.getChildren.add(where)
        list(source.sources.map(_._1), "Files for the AI")
        missed((if source.omitted.size > Porting.maxNamed then s"It gets the names of the first ${Porting.maxNamed} and the number of the others" else "It gets only their names") +
          ", so that it does not guess what is in them. What depends on them may be left out.")
        content.getChildren.addAll(row(label("AI", "field-label"), providerBox()), absentNote())
        wish.setPromptText("What matters to you? For example: only the action that sorts lines. You can leave it empty.")
        wish.setAccessibleText("What matters to you")
        wish.setWrapText(true)
        wish.setPrefRowCount(2)
        wish.setMinHeight(54)
        content.getChildren.add(wish)
    val (others, modules) = source.neighbours.partition(_.plugin)
    val choices = ((modules ++ source.taken).sortBy(_.name).map(module => module.name -> module.title)).map { (name, title) =>
      val choice = CheckBox(title)
      choice.setSelected(source.added(name))
      choice.setMnemonicParsing(false)
      name -> choice
    }
    if choices.nonEmpty then
      content.getChildren.add(label("Other modules beside the plugin stay here. Choose those whose code or resources the plugin needs, then press “Take the chosen modules” to see what changes:", "muted small wrap"))
      content.getChildren.addAll(choices.map(_._2)*)
    if others.nonEmpty then
      content.getChildren.add(label("Other plugins in this folder are never taken: " + others.map(_.label).mkString(", ") + ".", "muted small wrap"))
    val scroll = ScrollPane(content)
    scroll.setFitToWidth(true)
    // As much as there is to choose from; a lower screen scrolls all of it.
    scroll.setPrefViewportHeight(450)
    val more = ButtonType("Take the chosen modules", ButtonBar.ButtonData.LEFT)
    val rewrite = ButtonType("Port with AI", ButtonBar.ButtonData.OK_DONE)
    val plain = ButtonType(if refusal.isEmpty then "Without AI" else "Create", if refusal.isEmpty then ButtonBar.ButtonData.OTHER else ButtonBar.ButtonData.OK_DONE)
    val buttons = Option.when(choices.nonEmpty && !source.report.paid)(more).toVector ++ Vector(if refusal.isEmpty || source.report.manifest.nonEmpty then ButtonType.CANCEL else ButtonType.CLOSE) ++
      Option.when(source.report.manifest.nonEmpty)(plain) ++ Option.when(refusal.isEmpty)(rewrite)
    val dialog = ui.dialog("Port a JetBrains plugin", source.report.name, scroll, 620, stage, buttons*)
    def wanted = choices.filter(_._2.isSelected).map(_._1).toSet
    // What is shown must be about the chosen modules, whatever is made from them.
    def fit(): Unit =
      val same = wanted == source.added
      Option(dialog.getDialogPane.lookupButton(more)).foreach(_.setDisable(same))
      Option(dialog.getDialogPane.lookupButton(rewrite)).foreach(_.setDisable(!same || absent.get))
      Option(dialog.getDialogPane.lookupButton(plain)).foreach(_.setDisable(!same))
    choices.foreach(_._2.selectedProperty().addListener((_, _, _) => fit()))
    fit()
    // The code goes with a button and never with an Enter that was meant for something else.
    Option(dialog.getDialogPane.lookupButton(rewrite)).foreach(_.asInstanceOf[Button].setDefaultButton(false))
    val found: javafx.beans.value.ChangeListener[java.lang.Boolean] = (_, _, _) => fit()
    absent.addListener(found)
    val chosen = try dialog.showAndWait().orElse(ButtonType.CANCEL) finally absent.removeListener(found)
    keepPort(source.folder, if refusal.isEmpty || chosen == more then wanted else source.added, wish.getText)
    if chosen == more then portFrom(source.folder, wanted, wish.getText)
    else if chosen == plain then createFrom(source.id) { folder =>
      JetBrainsImport.make(source.report, folder)
      Kit.addRules(folder)
      Porting.remember(folder, source.report)
      forgetPort(source.folder)
    }
    else if chosen == rewrite then
      send("Port this JetBrains plugin to aivrelon." + (if wish.getText.isBlank then "" else "\n" + wish.getText.trim), None, Some(source),
        // Nothing was sent: the choice and the words are still there.
        refused = () => Platform.runLater(() => if project.isEmpty && !busy.get then askPort(source, wish.getText)))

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
    // Tab writes; Shift+Tab and Escape lead out, so the keyboard is never caught here.
    area.setAccessibleText("Text of the file")
    area.setAccessibleHelp("Tab writes two spaces. Shift+Tab goes back to the files, Escape goes on to the request.")
    area.addEventFilter(KeyEvent.KEY_PRESSED, event =>
      if event.getCode == KeyCode.ESCAPE then
        ask.requestFocus()
        event.consume()
      else if event.getCode == KeyCode.TAB && event.isShiftDown then
        files.requestFocus()
        event.consume()
      else if event.getCode == KeyCode.TAB && !event.isShortcutDown && area.isEditable then
        area.replaceSelection("  ")
        event.consume())
    area.textProperty().addListener((_, _, _) => showVerdict())
    val editor = VBox(VirtualizedScrollPane(area))
    VBox.setVgrow(editor.getChildren.get(0), Priority.ALWAYS)
    editor.getStyleClass.add("editor-shell")
    files.setAccessibleText("Files")
    files.setCellFactory(_ => named[String](identity))
    files.getSelectionModel.selectedItemProperty().addListener((_, _, name) =>
      if !listing && name != null && !opened.contains(name) then 
        // Fast keys select several files before the first one opens: only the one that is still selected does.
        Platform.runLater(() => if files.getSelectionModel.getSelectedItem == name && !opened.contains(name) then (if save() then openFile(name) else selectFile())))
    val add = button("Add file…", "link-button")(addFile())
    val remove = button("Delete", "link-button")(deleteFile())
    val left = VBox(6, files, row(add, remove))
    VBox.setVgrow(files, Priority.ALWAYS)
    left.setPadding(Insets(10, 6, 10, 10))
    left.setMinWidth(150)

    chatScroll.setFitToWidth(true)
    chat.getStyleClass.add("chat-messages")
    VBox.setVgrow(chatScroll, Priority.ALWAYS)
    ask.setPromptText("What should change?\nEnter sends, Shift+Enter starts a new line.")
    ask.setWrapText(true)
    ask.setPrefRowCount(3)
    ask.setMinHeight(64)
    ask.setAccessibleText("Request to the AI")
    ask.addEventFilter(KeyEvent.KEY_PRESSED, event => if event.getCode == KeyCode.ENTER && !event.isShiftDown then
      event.consume()
      if !busy.get && ask.getText.trim.nonEmpty then (if absent.get then say(absentWords) else sendTyped()))
    val go = button("Send", "primary-button")(sendTyped())
    go.disableProperty().bind(busy.or(blank(ask)).or(absent))
    val stop = button("Stop")(stopAi())
    stop.visibleProperty().bind(busy)
    stop.managedProperty().bind(busy)
    provider.addListener((_, _, _) => showPayload())
    withReport.selectedProperty().addListener((_, _, _) => showPayload())
    withReport.managedProperty().bind(withReport.visibleProperty())
    val look = button("What is sent…", "link-button")(showPrompt(false))
    forget.managedProperty().bind(forget.visibleProperty())
    // What is on its way has them already.
    forget.disableProperty().bind(busy)
    undoButton.visibleProperty().set(false)
    undoButton.managedProperty().bind(undoButton.visibleProperty())
    val right = VBox(8, paneHeader("AI", providerBox()), chatScroll, undoButton, ask, withReport, row(go, stop, space(), look), absentNote(), payload, forget)
    right.setPadding(Insets(6, 12, 10, 10))
    right.setMinWidth(250)

    result.setEditable(false)
    result.setWrapText(true)
    result.getStyleClass.add("code-output")
    VBox.setVgrow(result, Priority.ALWAYS)
    fix.disableProperty().bind(busy.or(absent))
    fix.managedProperty().bind(fix.visibleProperty())
    fixLook.visibleProperty().bind(fix.visibleProperty())
    fixLook.managedProperty().bind(fix.visibleProperty())
    unsendable.managedProperty().bind(unsendable.visibleProperty())
    fix.setTooltip(Tooltip("Sends this result and the files of the plugin to the AI"))
    stopCheck.visibleProperty().bind(checking)
    stopCheck.managedProperty().bind(checking)
    // A screen reader can stand on the verdict and is told when it changes.
    verdict.setFocusTraversable(true)
    verdict.setMinWidth(0)
    verdict.setWrapText(true)
    verdict.setMinHeight(Region.USE_PREF_SIZE)
    HBox.setHgrow(verdict, Priority.ALWAYS)
    verdict.setMaxWidth(Double.MaxValue)
    Vector(stopCheck, fixLook, fix).foreach(_.setMinWidth(Region.USE_PREF_SIZE))
    val bottom = VBox(6, row(verdict, stopCheck, fixLook, fix), unsendable, result)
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
    packButton.disableProperty().bind(checking.or(packing))
    stopTrying.setVisible(false)
    stopTrying.managedProperty().bind(stopTrying.visibleProperty())
    title.setMinWidth(0)
    title.setTooltip(Tooltip())
    title.getTooltip.textProperty().bind(title.textProperty())
    Vector(checkButton, packButton, stopTrying, tryButton).foreach(_.setMinWidth(Region.USE_PREF_SIZE))
    val head = row(title, iconButton("Show the folder", "folder")(showFolder()), space(), checkButton, packButton, stopTrying, tryButton)
    head.setPadding(Insets(12, 16, 8, 16))
    pluginPage.setTop(head)
    pluginPage.setCenter(split)

  /** Names that are too long for a list are shown whole under the mouse. */
  private def named[A](text: A => String): ListCell[A] = new ListCell[A]:
    override protected def updateItem(item: A, empty: Boolean): Unit =
      super.updateItem(item, empty)
      val shown = if empty || item == null then null else text(item)
      setText(shown)
      setTooltip(if shown == null then null else Tooltip(shown))

  private def openPlugin(chosen: Workspace): Unit =
    leave()
    project = Some(chosen)
    opened = None
    ask.setText(drafts.open(Drafts.of(chosen.folder)))
    undo = Vector.empty
    undoButton.setVisible(false)
    earlier = Vector.empty
    withReport.setSelected(false)
    chat.getChildren.clear()
    stamp = Vector.empty
    look(chosen)
    center.getChildren.setAll(pluginPage)
    title.setText(chosen.name)
    showReport(None)
    refreshPlugins()
    openFile(PluginManifest.fileName)
    say(chosen.folder.toString)
    if Saving.broken(chosen) then askWhole(chosen, "The last save of this plugin did not come to its end, so its files may not fit together. aivrelon takes nothing from here until you have looked at them." + Saving.earlier(chosen))
    else if Saving.unfinished(chosen).nonEmpty then bubble("STUDIO", "A save of this plugin did not come to its end." + Saving.earlier(chosen) + "\nDelete these copies when you do not need them.", "system")
    offerKept()

  /** The button is about the saves that failed until now: one that fails later is another question. */
  private def askWhole(open: Workspace, text: String): Unit =
    val seen = Saving.failures(open)
    bubble("STUDIO", text, "error", Some("The files are fine as they are" -> { () =>
      Try(Saving.accept(open, seen)) match
        case Success(true) => say("aivrelon may take these files again")
        case Success(false) => anotherFailed(open)
        case Failure(error) => fail("This could not be written down", InBackground.message(error))
      !Saving.failures(open).exists(seen)
    }))
  private def anotherFailed(open: Workspace): Unit =
    say("Another save failed meanwhile, so aivrelon still takes nothing from here")
    askWhole(open, "Another save of this plugin did not come to its end meanwhile. Look at the files once more." + Saving.earlier(open))
  /** Half of a save must not leave Studio without a word. */
  private def whole(open: Workspace): Boolean =
    val seen = Saving.failures(open)
    !Saving.broken(open) || ui.confirm("Take these files as they are?",
      "The last save of this plugin did not come to its end, so its files may not fit together." + Saving.earlier(open), "Take them", stage, danger = true) &&
      (Try(Saving.accept(open, seen)) match
        case Success(fine) =>
          if !fine then anotherFailed(open)
          fine
        case Failure(error) =>
          fail("This could not be written down", InBackground.message(error))
          false)

  private def openFile(name: String): Unit = project.foreach { open =>
    opened = Some(name)
    val state = open.state(name)
    loaded = state.toOption.collect { case FileState.Shown(_, bytes) => bytes }
    unseen = None
    unshown = state.toOption.collect { case FileState.Hidden(reason) => reason }
    if state.exists(_.isInstanceOf[FileState.Hidden]) then InBackground(open.print(name))(found =>
      if project.contains(open) && opened.contains(name) && loaded.isEmpty && unseen.isEmpty then unseen = found.toOption.flatten)
    state.flatMap {
      case FileState.Shown(text, _) => Right(text)
      case FileState.Hidden(reason) => Left(reason)
      case FileState.Absent => Left(s"There is no file \"$name\".")
    } match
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

  /** `bytes` are what was put on the disk. Whatever is there a moment later is a change of somebody else. */
  private def written(open: Workspace, name: String, bytes: Array[Byte]): Unit =
    onDisk = area.getText
    loaded = Some(bytes)
    title.setText(open.name)
    refreshFiles()
    // What was checked is older than this, whatever the look finds a moment later.
    outdated = checked.nonEmpty
    look(open)
    showVerdict()

  /** Saves the open file. False when the user has to look at something first. What another program wrote meanwhile is
    * replaced only after a question, and never when Studio cannot show what it is.
    */
  private def save(): Boolean = (project, opened) match
    case (Some(open), Some(name)) if edited =>
      /** `seen` is what the person knows about: only that is replaced. */
      def write(seen: Option[Array[Byte]]): Boolean = open.write(name, area.getText, seen) match
        case Right(bytes) =>
          written(open, name, bytes)
          if seen.exists(Workspace.mixed) then say(s"The lines of $name ended in different ways. Now they all end the same way.")
          true
        case Left(reason) =>
          fail("The file was not saved", reason)
          false
      open.state(name) match
        case Right(FileState.Shown(_, bytes)) if Saving.same(Some(bytes), loaded) => write(Some(bytes))
        case Right(FileState.Shown(text, bytes)) if text == area.getText =>
          written(open, name, bytes)
          true
        case Right(FileState.Shown(_, bytes)) =>
          ui.confirm(s"Replace the newer $name?", "Another program changed this file while you edited it. Your version will replace it.", "Replace", stage, danger = true) && write(Some(bytes))
        case Right(FileState.Absent) =>
          ui.confirm(s"Save $name again?", "Another program deleted this file while you edited it.", "Save", stage) && write(None)
        case Right(FileState.Hidden(reason)) => saveCopy(open, name, reason)
        case Left(reason) => saveCopy(open, name, reason)
    case _ => true

  private def saveCopy(open: Workspace, name: String, reason: String): Boolean =
    val copy = ButtonType("Save a copy", ButtonBar.ButtonData.OK_DONE)
    val (dir, leaf) = name.splitAt(name.lastIndexOf('/') + 1)
    val dot = leaf.lastIndexOf('.')
    val (stem, end) = if dot > 0 then leaf.splitAt(dot) else (leaf, "")
    // It stays beside the file as long as the folder leaves any place for a name; a long name gets shorter.
    def names(folder: String) = (1 to 50).map { number =>
      val mark = "-copy" + (if number == 1 then "" else number.toString) + end.take(20)
      folder + stem.take((200 - folder.length - mark.length).min(150).max(0)) + mark
    }
    val place = (names(dir) ++ names("")).find(other => open.state(other).contains(FileState.Absent))
    ui.choose(s"$name is not what you opened", s"Another program changed it: $reason Studio does not replace what it cannot show. " +
      place.fold("Copy your text from the editor.")(free => s"Your text can be saved as\n$free"), ButtonType.CANCEL +: place.map(_ => copy).toVector, stage) == copy && {
      place match
        case None => false
        case Some(free) => open.write(free, area.getText, None) match
          case Right(_) =>
            openFile(free)
            say("Your text is in " + free)
            true
          case Left(problem) =>
            fail("The copy was not saved", problem)
            false
    }

  private def addFile(): Unit = for
    open <- project if save()
    name <- ui.prompt("Add a file", "main.py", "Add")
  do
    if open.locate(name).exists(Files.exists(_)) then fail("Cannot add this file", s"\"$name\" exists already.")
    else open.write(name, "", None) match
      case Right(_) => openFile(name)
      case Left(reason) => fail("Cannot add this file", reason)

  /** A file that Studio does not show may be larger than the memory, so it is looked at away from the window. */
  private def deleteUnseen(open: Workspace, name: String, reason: String): Unit =
    say(s"Looking at $name…")
    val before = unseen
    InBackground(open.print(name)) { found =>
      if project.contains(open) && opened.contains(name) then found.toOption.flatten match
        case None => fail("The file was not deleted", s"$name cannot be read.")
        // It became a text while it was looked at, and nobody has seen that.
        case Some(now) if now.shown =>
          openFile(name)
          say(s"Another program replaced $name, so nothing was deleted. This is what is there now.")
        case Some(now) =>
          say("Ready")
          val newer = if before.contains(now) then "" else "Another program may have changed this file after you opened it. "
          if ui.confirm(s"Delete $name?", s"Studio cannot show you what is in it: $reason Undo does not bring it back. ${newer}The file will be deleted from the plugin folder.", "Delete", stage, danger = true) then
            say(s"Deleting $name…")
            InBackground(open.delete(name, now)) { outcome =>
              outcome.fold(error => Left(InBackground.message(error)), identity) match
                case Left(problem) => fail("The file was not deleted", problem)
                case Right(_) =>
                  say(name + " was deleted")
                  if project.contains(open) && opened.contains(name) then openFile(PluginManifest.fileName)
            }
    }

  private def deleteFile(): Unit = for open <- project; name <- opened do
    val state = open.state(name)
    if name == PluginManifest.fileName || Kit.rules(name) then say(name + " is needed and stays")
    else if unshown.nonEmpty then state match
      case Right(FileState.Hidden(reason)) => deleteUnseen(open, name, reason)
      // Nobody has seen this text yet.
      case _ =>
        openFile(name)
        say(s"Another program replaced $name, so nothing was deleted. This is what is there now.")
    else
      val now = open.bytes(name)
      val newer = loaded.nonEmpty && !Saving.same(now, loaded)
      state match
        case Right(FileState.Hidden(reason)) =>
          fail("The file was not deleted", s"Another program changed $name: $reason Studio does not delete what it cannot show.")
        case _ => if ui.confirm(s"Delete $name?", (if newer then "Another program changed this file after you opened it. " else "") +
          "The file will be deleted from the plugin folder" + (if edited then ", with what you wrote and did not save." else "."), "Delete", stage, danger = true) then
          open.delete(name, now) match
            case Right(_) => openFile(PluginManifest.fileName)
            // The text and its history stay in the editor.
            case Left(reason) => fail("The file was not deleted", reason)

  private def showFolder(): Unit = project.foreach { open =>
    val program = if PlatformTools.mac then "/usr/bin/open" else if PlatformTools.windows then "explorer.exe" else "xdg-open"
    Try(ProcessBuilder(program, open.folder.toString).start()).failed.foreach(error => fail("Cannot open the folder", InBackground.message(error)))
  }

  /** Notices changes from here and from other programs, and keeps the plugin in aivrelon fresh after "Try". */
  private def watch(): Unit = for open <- project if !watching do
    watching = true
    val ask = updates.question
    ticks += 1
    // A program may write as many bytes and put the old time back, so what matters is read again now and then.
    val now = ticks % 5 == 0
    val deep = now && !checking.get && (updates.follows.nonEmpty || fresh && checked.exists(_.digest.nonEmpty))
    val (name, before) = (opened.filter(_ => now), loaded)
    InBackground {
      val look = looks.incrementAndGet()
      val seen = open.look(deep)
      (look, seen, ask(), name.exists(file => before.nonEmpty && !Saving.same(open.bytes(file), before)))
    } { outcome =>
      watching = false
      outcome.foreach { (look, seen, answer, other) =>
        if project.contains(open) && !closed then
          show(open, look, seen.stamp)
          if checked.exists(last => last.files.stamp == seen.stamp && (last.files.differs(seen) || last.digest.nonEmpty && seen.unknown.nonEmpty)) then
            outdated = true
            showVerdict()
          if other && name == opened && loaded == before then changedOutside(name.get)
          updates.heard(answer, seen)
      }
    }
  private var ticks = 0

  /** Looks at the files away from the window. */
  private def look(open: Workspace): Unit =
    val number = looks.incrementAndGet()
    InBackground(open.stamp)(_.foreach(now => if project.contains(open) then show(open, number, now)))

  /** The window shows the files as they were at this look. */
  private def show(open: Workspace, look: Long, now: Workspace.Stamp): Unit = if look > shownLook then
    shownLook = look
    if now != stamp then
      stamp = now
      refreshFiles()
      title.setText(open.name)
      showVerdict()
      // One that is not shown stays as it was remembered: nobody has seen the new one either.
      opened.filterNot(name => if unshown.nonEmpty then open.state(name).exists(_.isInstanceOf[FileState.Hidden]) else Saving.same(open.bytes(name), loaded)).foreach(changedOutside)
  private def changedOutside(name: String): Unit =
    if !edited then openFile(name)
    else
      val theirs = project.flatMap(_.bytes(name))
      if !told.exists((mine, last) => mine == loaded && Saving.same(last, theirs)) then
        told = Some((loaded, theirs))
        val found = s"Another program changed $name too. Studio asks before it saves your version."
        // Why nothing was sent is still what the person has to know.
        say(if refused.nonEmpty && status.getText == refused then s"$refused $found" else found)
  /** The edit and the version of another program that the person knows of: each is told once. */
  private var told = Option.empty[(Option[Array[Byte]], Option[Array[Byte]])]
  /** The last reason why a shown request was not sent. */
  private var refused = ""

  // Check, try, pack

  private def fresh: Boolean = !edited && !outdated && Workspace.whole(stamp) && checked.exists(_.files.stamp == stamp)

  private def showReport(shown: Option[Checked]): Unit =
    checked = shown
    outdated = false
    result.setText(shown.fold(introduction)(_.report.toString))
    result.positionCaret(0)
    showVerdict()

  /** What this plugin is and what can be done next, for somebody who opens it for the first time. */
  private def introduction: String =
    project.flatMap(_.manifest.toOption).fold("")(manifest =>
      s"${manifest.name} · ${manifest.details}\n" + (if manifest.description.isEmpty then "" else manifest.description + "\n") + "\n") +
      """Say on the right what should change, or change the files here. Then:
        |•  Check reads plugin.json. It starts a script on this computer with a sample file, sends it the events it asked for and uses the buttons, fields, switches, sliders and the first row of the lists in its panel once. Programs and AI requests of the script are not started. Java sources are compiled, a finished jar is only looked into, and nothing of it runs.
        |•  Try opens the plugin in aivrelon. It asks you the first time and whenever the plugin wants to do more; until you press Stop updating, what you save goes there without a question.
        |•  Pack makes one file for others.""".stripMargin

  private def showVerdict(): Unit =
    val now =
      if checking.get then "Checking…"
      else checked.fold("Not checked yet")(last =>
        if !Workspace.whole(stamp) then "Checked, but there are too many files to follow their changes"
        else if !fresh then "Changed since the last check"
        else if last.report.ok && last.digest.isEmpty then "Checked, but not every change can be noticed"
        else if last.report.ok then "✓  No problems found" else "The plugin has a problem")
    if now != verdict.getText then
      verdict.setText(now)
      verdict.setAccessibleText("Result of the check: " + now)
      verdict.notifyAccessibleAttributeChanged(javafx.scene.AccessibleAttribute.TEXT)
    val failed = !checking.get && fresh && checked.exists(!_.report.ok)
    val known = checked.exists(_.digest.nonEmpty)
    unsendable.setText("Studio cannot send this result to the AI, because nobody can know that it is still about these files: " +
      checked.flatMap(_.files.unknown).getOrElse("they could not be read") + ". You can copy it into your request.")
    unsendable.setVisible(failed && !known)
    fix.setVisible(failed && known)
    withReport.setVisible(failed && known)
    showPayload()

  /** Everything that leaves this computer, before it does, and what of it is cut. */
  private def showPayload(): Unit =
    val withResult = withReport.isVisible && withReport.isSelected
    val sent = earlier.takeRight(Assistant.maxEarlier)
    val parts = Vector("Your request", "the files of this plugin",
      if sent.isEmpty then "" else if sent.size == 1 then "your earlier request" else s"your last ${sent.size} requests",
      if withResult then "the result of the check" else "").filter(_.nonEmpty)
    val result = checked.map(_.report.toString.length).getOrElse(0)
    val text = if provider.get == null then "" else Vector(
      s"${parts.init.mkString(", ")} and ${parts.last} go to ${provider.get.place}, with any key that stands in them. Files whose names begin with a dot stay here, and of those that Studio cannot show only the names go.",
      if fix.isVisible then "Fix with AI sends the result of the check too." else "",
      if fix.isVisible || withResult then "The result can repeat what the plugin printed, also from hidden files." else "",
      if (fix.isVisible || withResult) && result > Assistant.maxReport then s"It is long: the middle of its $result characters is left out, ${Assistant.maxReport} go." else "",
      if sent.exists(_.length > Assistant.maxWords) then s"Of an earlier request at most ${Assistant.maxWords} characters go." else "").filter(_.nonEmpty).mkString(" ")
    payload.setText(text)
    forget.setVisible(earlier.nonEmpty)
  /** The whole request, and from here exactly this one can be sent. Looking changes nothing: an edit that is not saved is
    * taken from the editor, and it is saved when the request goes.
    */
  private def showPrompt(repair: Boolean): Unit = if provider.get != null then
    val link = if repair then "What Fix sends" else "What is sent"
    val text = if repair then StudioWindow.repair else ask.getText.trim
    val typed = opened.filter(_ => edited).map(_ -> area.getText)
    val report = repair || withReport.isVisible && withReport.isSelected
    val (name, words, last, before) = (opened, area.getText, checked, earlier)
    /** Nothing that the shown request was made of is another one by now. */
    def same(ready: Outgoing) = !closed && project == ready.target && provider.get == ready.kind && opened == name && area.getText == words && (earlier eq before) &&
      (!report || checked == last && !outdated)
    val here = opened
    /** Only the words about what really happened: an edit may be on the disk by now. */
    def unsent(): Unit = say(if opened != here then s"Your text is in ${opened.getOrElse("")}. Nothing was sent. Open “$link” again."
      else s"Your edit was saved. Nothing was sent, because the files changed at that moment. Open “$link” again.")
    def again(): Unit =
      refused = s"Something changed meanwhile, so nothing was saved and nothing was sent. Open “$link” again."
      // What changed is said after it, also when it was said before.
      told = None
      say(refused)
    say("Putting the request together…")
    prepare(text, project, None, report, typed) {
      case Left(reason) => say(reason)
      case Right(ready) if closed || project != ready.target => ()
      case Right(ready) if !same(ready) => again()
      case Right(ready) =>
        say("This is what is sent")
        val shown = TextArea(ready.prompt)
        shown.setEditable(false)
        shown.setWrapText(true)
        shown.setPrefSize(720, 460)
        shown.setAccessibleText("Everything that is sent")
        val go = ButtonType("Send this", ButtonBar.ButtonData.OK_DONE)
        val to = ready.kind match
          case server: Ai.Server => s"${server.place}, ${server.base}"
          case other => other.place
        val first = typed.fold("")((name, _) => s" $name is not saved yet; “Send this” saves it first" +
          (if ready.target.exists(live) then ", and aivrelon, which is being updated from this folder, gets it and may start it." else "."))
        val names = ready.seen.toVector.flatMap(_.files).collect { case (name, FileState.Hidden(reason)) => s"•  $name — $reason" }
        val content = VBox(8, label(s"${if repair then "“Fix with AI” sends this" else "This goes"} to $to.$first If you change something and press ${if repair then "Fix with AI" else "Send"} later, the newer files go.", "muted small wrap"), shown)
        if names.nonEmpty then
          val list = TextArea(names.mkString("\n"))
          list.setEditable(false)
          list.setPrefRowCount(names.size.min(4))
          list.setMinHeight(44)
          list.setAccessibleText("Files that go by name only")
          content.getChildren.addAll(label("Of these files only the names go:", "muted small wrap"), list)
        if absent.get then content.getChildren.add(1, label(absentWords, "small wrap"))
        val dialog = ui.dialog("AI", "What is sent", content, 760, stage, (ButtonType.CLOSE +: Option.when(text.nonEmpty && !absent.get)(go).toVector)*)
        // What leaves this computer goes with a button and never with an Enter that was meant for something else.
        Option(dialog.getDialogPane.lookupButton(go)).foreach(_.asInstanceOf[Button].setDefaultButton(false))
        if dialog.showAndWait().orElse(ButtonType.CLOSE) == go then
          if busy.get then say("The AI is busy with another request, so this one was not sent.")
          else if !same(ready) then again()
          else
            // Stop works from here on. All files are compared before anything is written: saving may already start a new
            // version in aivrelon.
            val asked = Request(text, project)
            asking = Some(asked)
            busy.set(true)
            def over(): Unit =
              busy.set(false)
              if asking.contains(asked) then asking = None
            InBackground(ready.disk.forall(_.still) && (!report || last.exists(one => ready.target.forall(open => one.files.proves(open.look(true)))))) { fine =>
              if closed || asked.stopped then
                over()
                say("Stopped. Nothing was saved and nothing was sent.")
              else if !fine.getOrElse(false) || !same(ready) then
                over()
                again()
              else if !save() then
                over()
                say("Your edit was not saved, so nothing was sent.")
              else if asked.stopped then
                over()
                say("Stopped. Nothing was sent.")
              else if opened != here || typed.exists((name, _) => ready.seen.exists(_.changed(name))) then
                over()
                unsent()
              else
                over()
                transmit(ready, () => sentWords(text), () => ())
            }
    }

  /** Reads everything that one request sends, away from the window: there may be hundreds of files. */
  private def prepare(text: String, target: Option[Workspace], port: Option[PortSource], report: Boolean, typed: Option[(String, String)] = None)(done: Either[String, Outgoing] => Unit): Unit =
    val (kind, last, before) = (provider.get, checked, if target.isEmpty then Vector.empty else earlier)
    InBackground {
      val disk = target.map(_.snapshot)
      val seen = disk.map(files => typed.fold(files)(files.typed(_, _)))
      // An edit of a file that is another kind of file by now would be missing in the request.
      val lost = typed.map(_._1).filter(name => disk.exists(files => !files.state(name).isInstanceOf[FileState.Shown]))
      // The last check must be about these files, down to what is in them: those on the disk and those that are sent.
      val current = last.filter(one => target.exists(open => one.files.proves(open.look(true))) &&
        seen.forall(files => one.digest.exists(files.within)))
      if lost.nonEmpty then Left(s"Another program replaced ${lost.get} while you edited it. Save your text first: Studio asks where.")
      else if seen.exists(_.size > StudioWindow.maxSent) then Left("The files of this plugin are more than five million characters, too much for an AI. Move large ones into a hidden folder.")
      else if report && current.isEmpty then Left(StudioWindow.newer)
      else
        val problems = Option.when(report)(current).flatten.map(_.report).filter(!_.ok).map(_.toString)
        Right(Outgoing(text, target, disk, seen, kind, port, Assistant.prompt(text.trim, seen, before, problems, port)))
    } { outcome =>
      val ready = outcome.fold(error => Left(InBackground.message(error)), identity)
      // A newer check may have come to its end meanwhile: nothing is wrong with that one.
      if ready.left.exists(_ == StudioWindow.newer) && target == project && checked == last then
        outdated = true
        showVerdict()
      done(ready)
    }

  /** Every check goes through here. A program starts only when the person has seen its command for this very plugin. */
  private def check(): Unit = for open <- project do
    if !checking.get && save() then checkSaved(open)

  /** The files as they are on disk. An edit that is not saved stays in the editor. */
  private def checkSaved(open: Workspace): Unit =
    // What is saved while a check runs is checked after it.
    if checking.get then checkAgain = Some(open)
    else
      open.manifest.toOption.flatMap(PluginCheck.starts(open.folder, _)) match
        case Some(Right(command)) =>
          if !allowed.get(open.folder).contains(command) && ui.confirm("Start this program?",
              s"${PluginScript.shown(command)}\n\nThe check starts it on this computer, and it can do what you can do here. Check only plugins that you trust. Studio asks again when the command changes or after it was closed.", "Start and check", stage, danger = true) then
            allowed += open.folder -> command
          if allowed.get(open.folder).contains(command) then runCheck(open, command) else say("Not checked")
        case _ => runCheck(open, Vector.empty)

  private def runCheck(open: Workspace, command: Vector[String]): Unit =
    val stop = PluginCheck.Stop()
    checkStop = stop
    checking.set(true)
    checkAgain = None
    showVerdict()
    InBackground {
      val before = open.look(true)
      val report = Try(PluginCheck(open.folder, agreed = Some(command), stop = stop)).recover(error => PluginCheck.Report(false, Vector(InBackground.message(error)))).get
      val look = looks.incrementAndGet()
      (new Checked(report, before), look, open.look(true))
    } { outcome =>
      checking.set(false)
      if project.contains(open) then outcome match
        case _ if stop.done =>
          showReport(None)
          say("The check was stopped")
        case Success((last, look, after)) =>
          show(open, look, after.stamp)
          showReport(Some(last))
          // Also when the new content came under the old size and time.
          if last.files.differs(after) then
            outdated = true
            showVerdict()
        case Failure(error) => showReport(Some(new Checked(PluginCheck.Report(false, Vector(InBackground.message(error))), Workspace.Look(stamp, None))))
      else showVerdict()
      checkWaiting()
    }

  /** The check that waited for another one, unless a question about new changes is open: that answer comes first. */
  private def checkWaiting(): Unit = if !reviewing && !checking.get then
    val next = checkAgain.filter(project.contains)
    checkAgain = None
    next.foreach(checkSaved)

  /** Reads plugin.json once more between two looks at the files: the mistakes are those of exactly these files. */
  private[studio] def showMistakes(open: Workspace): Unit =
    val number = looks.incrementAndGet()
    InBackground {
      val before = open.look(true)
      val found = open.manifest
      (before, found, open.look(true))
    } {
      case Failure(error) => if project.exists(_.folder == open.folder) then fail("plugin.json could not be read", InBackground.message(error))
      case Success((before, found, after)) => if project.exists(_.folder == open.folder) then
        show(open, number, after.stamp)
        found match
          case Left(problems) if !before.differs(after) =>
            showReport(Some(new Checked(PluginCheck.Report(false, "plugin.json has mistakes:" +: problems.map("  " + _)), before)))
          case _ => say("plugin.json had mistakes, and it was changed at that moment. Try once more.")
    }

  private def tryOut(): Unit = for open <- project if save() && whole(open) do open.manifest match
    case Left(_) => showMistakes(open)
    case Right(manifest) =>
      launcher.program.orElse(chooseAivrelon()).foreach { program =>
        Try((requests.version(program), requests.speaks(program))) match
          case Failure(error) => fail("Cannot open aivrelon", InBackground.message(error))
          case Success((version, known)) =>
            if known || strangers((program, version)) || ui.confirm("Send it to this aivrelon?",
                s"$program\nhas not told Studio yet what it can do: it is an older version, or it was not started since it was installed. An older one switches the plugin on even if you switched it off there, and does not say what became of it. It gets a copy of the plugin as it is now, and nothing that you save later. Every other older aivrelon that runs on this computer looks into the same place and may take the copy first. Once one has it, Studio cannot call it back.", "Send", stage, danger = true) then
              if !known then strangers += program -> version
              updates.start(open, manifest.id, program, version, known)(openProgram(launcher, program)) {
                case Failure(error: Updates.NotOpened) => fail("aivrelon could not be opened", InBackground.message(error) +
                  "\n\nThe plugin had been handed over already, and Studio is taking it back now. If aivrelon runs, it may still ask about it.")
                case Failure(error) => fail("The plugin was not sent to aivrelon", InBackground.message(error))
                case Success(_) => sentTo(open, program, known)
              }
      }
  private def sentTo(open: Workspace, program: Path, known: Boolean): Unit =
    say(if known then "Sent to aivrelon. It asks you to confirm the plugin the first time. After that what you save goes there too."
    else "This version was sent to aivrelon. What you save later goes there only when you press Try again.")
    updates.silence {
      if ui.confirm("aivrelon did not take the plugin", s"This aivrelon may be older than plugins, or it did not start:\n$program\nUpdate it, or choose another one.", "Choose another…", stage) then
        chooseAivrelon().foreach(_ => if project.contains(open) then tryOut())
    }

  private def chooseAivrelon(): Option[Path] =
    val chooser = FileChooser()
    chooser.setTitle("Where is aivrelon?")
    chooser.getExtensionFilters.add(if PlatformTools.mac then FileChooser.ExtensionFilter("aivrelon", "*.app") else FileChooser.ExtensionFilter("aivrelon", "aivrelon.exe"))
    val found = Option(chooser.showOpenDialog(stage)).flatMap(file => Launcher.fromChoice(file.toPath))
    found.foreach(program => prefs.put("aivrelon", program.toString))
    found

  private def pack(): Unit = for open <- project if !packing.get && save() && whole(open) do open.manifest match
    case Left(_) => showMistakes(open)
    case Right(manifest) if Porting.reminder(open.folder).forall(text => ui.confirm("Pack a ported plugin?", text, "Pack", stage)) =>
      packing.set(true)
      InBackground(open.leftOut) { found =>
        packing.set(false)
        if !closed && project.contains(open) then found.fold(error => Left(InBackground.message(error)), identity) match
          case Left(reason) => fail("The plugin was not packed", reason)
          case Right(names) => if packable(names) then
            val chooser = FileChooser()
            chooser.setTitle("Save the plugin as one file")
            chooser.setInitialFileName(s"${manifest.id}-${manifest.version}.aivplugin")
            chooser.getExtensionFilters.add(FileChooser.ExtensionFilter("aivrelon plugin", "*.aivplugin"))
            Option(chooser.showSaveDialog(stage)).foreach(file => packTo(open, file.toPath, Some(names)))
      }
    case _ => ()
  /** Try takes these files and a package does not, so the plugin could work here and not for others. */
  private def packable(names: Vector[String]): Boolean =
    names.isEmpty || {
      val list = ListView[String](FXCollections.observableArrayList(names*))
      list.setCellFactory(_ => named[String](identity))
      list.setAccessibleText("Files that a package leaves out")
      list.setPrefHeight((names.size * 26.0 + 8).min(220))
      list.setMinHeight(60)
      val go = ButtonType("Pack without them", ButtonBar.ButtonData.OK_DONE)
      ui.dialog("Pack", "Pack without these files?", VBox(8, label(s"Try takes them and a package does not: it has no rules of Studio, no node_modules and nothing whose name or folder begins with a dot. If the plugin reads one of ${if names.size == 1 then "them" else s"these ${names.size} files"}, give it another name first.", "wrap soft"), list),
        480, stage, ButtonType.CANCEL, go).showAndWait().orElse(ButtonType.CANCEL) == go
    }
  private[studio] def packTo(open: Workspace, target: Path, left: Option[Vector[String]] = None): Unit =
    InBackground(open.pack(target, left)) {
      case Success(Right(_)) => say("Packed: " + target)
      case Success(Left(reason)) => fail("The plugin was not packed", reason)
      case Failure(error) => fail("The plugin was not packed", InBackground.message(error))
    }

  // AI

  /** The words stay in the field until the request is really on its way. */
  private def sendTyped(): Unit =
    val text = ask.getText.trim
    send(text, project, accepted = () => sentWords(text))
  private def sentWords(text: String): Unit = if ask.getText.trim == text then ask.clear()

  // Checking again may start a program, and nobody has asked for that here: an old result is only told.
  private def fixProblems(): Unit = send(StudioWindow.repair, project, report = true)

  private def bubble(who: String, text: String, style: String, /** Done is done: a true answer ends the button. */ action: Option[(String, () => Boolean)] = None): Unit =
    val content = Label(text)
    content.setWrapText(true)
    content.setMinHeight(Region.USE_PREF_SIZE)
    content.getStyleClass.add("chat-text")
    val box = VBox(4, label(who, "chat-role"), content)
    box.getStyleClass.addAll("chat-bubble", style)
    action.foreach { (title, work) =>
      lazy val press: Button = button(title) {
        if work() then press.setDisable(true)
      }
      press.setWrapText(true)
      box.getChildren.add(press)
    }
    chat.getChildren.add(box)
    Platform.runLater(() => chatScroll.setVvalue(1))

  /** `accepted` runs when the request is on its way, `refused` when nothing was asked: then the words of the person must
    * not be lost.
    */
  private def send(text: String, target: Option[Workspace], port: Option[PortSource] = None, report: Boolean = withReport.isVisible && withReport.isSelected,
                   accepted: () => Unit = () => (), refused: () => Unit = () => ()): Unit =
    if text.trim.isEmpty || busy.get || absent.get || provider.get == null || !save() then refused()
    else
      busy.set(true)
      val asked = Request(text, target, port.nonEmpty)
      asking = Some(asked)
      // The answer is about the files as they are now, whatever is saved while the AI writes.
      prepare(text, target, port, target.nonEmpty && report) { ready =>
        busy.set(false)
        asking = None
        if closed then refused()
        else if asked.stopped then
          giveBack(asked)
          say("Stopped. Nothing was sent, and your words are still here.")
          refused()
        else if target != project then
          say(s"You left ${target.fold("the start page")(_.folder.getFileName.toString)} before the request was ready, so nothing was sent. Your words are still there.")
          giveBack(asked)
          refused()
        else ready match
          case Left(reason) =>
            giveBack(asked)
            say(reason)
            refused()
          case Right(all) => transmit(all, accepted, refused)
      }

  /** Sends exactly what was prepared, and perhaps shown. */
  private def transmit(ready: Outgoing, accepted: () => Unit, refused: () => Unit): Unit =
      import ready.*
      busy.set(true)
      val followed = Journal(kind.title, prompt.length)
      log.clear()
      logShown.set(true)
      val asked = Request(text, target, port.nonEmpty, Some(ready))
      Ai.ask(kind, prompt, secrets, followed.heard) match
        case Left(reason) =>
          answered(Left(reason), asked)
          refused()
        case Right(started) =>
          request = Some(started)
          asking = Some(asked)
          journal = Some(followed)
          heartbeat.playFromStart()
          beat()
          if target.nonEmpty then bubble("YOU", text, "user")
          accepted()
          // An answer that is there already must not be read on the thread of the window either.
          started.result.whenCompleteAsync((result, error) =>
            // An answer may be megabytes long, so it is read before the window gets it.
            val outcome = Try(
              if error != null then Left(Ai.refusal(kind, InBackground.message(error)) + Ai.keyNote(kind, secrets))
              else if result.cancelled then Left("Stopped.")
              else if result.timedOut then Left(kind.title + " said nothing for twenty minutes, so it was stopped.")
              else if result.exitCode != 0 || result.stdout.trim.isEmpty then Left(Ai.refusal(kind, result.combinedOutput) + Ai.keyNote(kind, secrets))
              else Assistant.parse(result.stdout, seen).flatMap(answer => port.fold(Right(answer))(Porting.merge(answer, _)))
            ).fold(problem => Left(InBackground.message(problem)), identity)
            Platform.runLater(() => answered(outcome, asked)))

  private def answered(found: Either[String, Answer], asked: Request): Unit = if !closed then
    val ready = asked.ready.get
    import ready.*
    // Stop counts also when the answer was there already and only had to be read.
    val outcome = if asked.stopped then Left("Stopped.") else found
    busy.set(false)
    request = None
    asking = None
    finished(outcome.fold(_.linesIterator.nextOption().getOrElse(""), answer => s"${kind.title} answered with ${counted(answer.changes.size, "file")}."))
    if outcome.isLeft then giveBack(asked)
    if target == project then
      outcome match
        case Left(reason) =>
          say(reason.linesIterator.nextOption().getOrElse(""))
          if target.isEmpty then
            if port.nonEmpty then say(portStays)
            if reason != "Stopped." then fail(if port.isEmpty then "There is no plugin yet" else "Nothing was ported", reason + (if port.isEmpty then "" else "\n\n" + portStays))
          else bubble("STUDIO", reason, "error")
        case Right(answer) =>
          say(kind.title + " answered")
          received(answer, asked)
    else outcome match
      // Somebody waited for it: it is looked at when its plugin is open again.
      case Right(answer) =>
        val key = target.map(_.folder)
        kept += key -> (kept.getOrElse(key, Vector.empty) :+ (answer, asked))
        if key == project.map(_.folder) then offerKept(Some(asked))
        else say(s"${kind.title} answered. ${target.fold("Press New plugin")(open => s"Open ${open.folder.getFileName}")} to look at the answer.")
      case Left(reason) => say(s"There is no answer for ${target.fold("your new plugin")(_.folder.getFileName.toString)}: " + reason.linesIterator.nextOption().getOrElse(""))

  /** Answers that came while their page was not open, each with its own button; `only` is one that has just come. */
  private def offerKept(only: Option[Request] = None): Unit =
    val key = project.map(_.folder)
    keptIdea.getChildren.clear()
    kept.getOrElse(key, Vector.empty).filter((_, asked) => key.isEmpty || only.forall(_ eq asked)).foreach { (answer, asked) =>
      val ready = asked.ready.get
      val words = s"${ready.kind.title} answered while you were elsewhere: ${counted(answer.changes.size, "file")}."
      def use(): Boolean =
        val free = !busy.get
        if !free then say("The AI is busy with another request. Look at this answer after it.")
        else if project.map(_.folder) == key && kept.getOrElse(key, Vector.empty).exists(_._2 eq asked) then
          kept += key -> kept(key).filterNot(_._2 eq asked)
          if key.isEmpty then offerKept()
          received(answer, Request(asked.text, project, ready.port.nonEmpty, Some(ready.copy(target = project))))
        free
      if key.isEmpty then keptIdea.getChildren.addAll(label(s"$words You asked: ${Assistant.shorten(ready.text, 200)}", "small wrap"), button("Look at the answer") { use(); () })
      else
        bubble("YOU", ready.text, "user")
        bubble("STUDIO", words, "system", Some("Look at the answer" -> (() => use())))
    }

  private def received(answer: Answer, asked: Request): Unit =
          val ready = asked.ready.get
          import ready.*
          if target.nonEmpty then
            earlier :+= text
            asked.remembered = true
            showPayload()
            bubble(kind.title.toUpperCase, if answer.text.isEmpty then "Done." else answer.text, "assistant")
          if answer.changes.nonEmpty then
            // Before the question too: nobody should read changes that cannot be saved any more.
            fitting(answer, ready) match
              case Left(reason) =>
                refused(reason)
                giveBack(asked)
                checkWaiting()
              case Right(_) => decide(answer, target) match
                case Some(Decision(checks, starts)) =>
                  def finish(): Unit =
                    if !apply(answer, ready, checks, starts) then giveBack(asked)
                    else if !checks && target.exists(open => updates.mayAsk(open.folder)) then
                      bubble("STUDIO", "aivrelon may still be asking about the version that it got before. A yes there installs that earlier version.", "system")
                    checkWaiting()
                  // An earlier stop that did not reach aivrelon has to reach it before anything is saved.
                  if target.forall(open => checks && !updates.unsettled(open.folder)) then finish()
                  else quiet(asked, ends = !checks) {
                    case Left(reason) =>
                      refused(reason)
                      giveBack(asked)
                      checkWaiting()
                    case Right(_) => finish()
                  }
                case None =>
                  // The words can be changed and sent again.
                  giveBack(asked)
                  if target.isEmpty then say(if port.nonEmpty then portStays else "The plugin was not created. Your idea is still here.")
                  else bubble("STUDIO", "The changes were not saved.", "system")
  private val portStays = "Nothing was ported. What you wrote and chose is kept: choose the same source code again to go on."
  /** The question, while a check that waits does not begin. Whatever the answer is, it goes on after that. */
  private def decide(answer: Answer, target: Option[Workspace]): Option[Decision] =
    reviewing = true
    val focus = stage.getScene.getFocusOwner
    val decision = try review(answer, target) finally reviewing = false
    if focus != null then focus.requestFocus()
    if decision.isEmpty then checkWaiting()
    decision

  private def counted(number: Int, what: String): String = s"$number $what${if number == 1 then "" else "s"}"

  /** The words of a request without an answer return, before those that were typed meanwhile. */
  private def giveBack(asked: Request): Unit =
    // It is a request to come again and not an earlier one: the AI must not read it twice.
    if asked.remembered && project.map(_.folder) == asked.target.map(_.folder) then
      asked.remembered = false
      val place = earlier.lastIndexOf(asked.text)
      if place >= 0 then earlier = earlier.patch(place, Nil, 1)
      showPayload()
    // What a button wrote was never typed, and nobody misses it before it is sent.
    if asked.sent || asked.text != StudioWindow.repair then asked.target match
      case None => if !asked.ports then idea.setText(Drafts.join(asked.text, idea.getText))
      case Some(open) if project.exists(_.folder == open.folder) => ask.setText(Drafts.join(asked.text, ask.getText))
      case Some(open) => if !drafts.add(Drafts.of(open.folder), asked.text) then say("The words of your request could not be kept.")

  private def refused(reason: String): Unit =
    say("Nothing was saved")
    bubble("STUDIO", reason, "error")

  /** Whether the files of the answer are still what the AI saw. An edit in another file stays in the editor: nothing is
    * written before the person agrees.
    */
  private def fitting(answer: Answer, asked: Outgoing): Either[String, Unit] = asked.seen.fold(Right(())) { seen =>
    def newer(names: Vector[String]) =
      Left(s"${names.mkString(", ")} changed after you sent the request, so nothing was saved and your version stays. Ask again.")
    val open = opened.filter(_ => edited)
    if open.exists(name => answer.changes.exists(_.name == name)) then newer(open.toVector)
    else Assistant.outdated(answer, seen) match
      case Vector() => Right(())
      case names => newer(names)
  }

  /** plugin.json as it will be on disk after this answer is saved. An edit that is not saved is not a part of it. */
  private def planned(answer: Answer, folder: Path): Option[Either[Vector[PluginProblem], PluginManifest]] =
    val space = Workspace(folder)
    Assistant.manifest(answer, space.read(PluginManifest.fileName).toOption, name => space.locate(name).exists(Files.exists(_)))
  /** The program that a check of the plugin would start then, as this computer would start it. */
  private def starts(next: Option[Either[Vector[PluginProblem], PluginManifest]], folder: Path): Option[Either[String, Vector[String]]] = next.flatMap {
    case Left(problems) => Some(Left("plugin.json has mistakes.\n" + problems.mkString("\n")))
    case Right(manifest) => PluginCheck.starts(folder, manifest)
  }

  /** Shows every change before anything is written. None when the person does not want them. */
  private def review(answer: Answer, target: Option[Workspace]): Option[Decision] =
    val view = DiffView()
    val list = ListView[FileChange]()
    // What happens to the file comes first: the end of a long name is cut.
    list.setCellFactory(_ => named[FileChange](item => (if unread(item) then "" else "✓ ") + (if item.after.isEmpty then "delete" else if item.before.isEmpty then "new" else "change") + " · " + item.name))
    list.getItems.setAll(answer.changes*)
    list.setAccessibleText("Changed files")
    lazy val parts = answer.changes.map(change => change -> Difference.parts(if change.diff.isEmpty then " (The file is empty.)" else change.diff)).toMap
    lazy val seen = scala.collection.mutable.HashSet.empty[(FileChange, Int)]
    /** Nobody can agree to what was not shown. */
    def unread(change: FileChange): Boolean = parts(change).indices.exists(index => !seen((change, index)))
    var place = (answer.changes.head, 0)
    val ok = ButtonType("Save and check", ButtonBar.ButtonData.OK_DONE)
    val only = ButtonType("Save only", ButtonBar.ButtonData.OTHER)
    val content = VBox(10)
    val dialog = ui.dialog("AI", "Save these changes?", content, 800, stage, ButtonType.CANCEL, only, ok)
    val where = label("", "muted small")
    val before = button("Previous part")(())
    val after = button("Next part")(())
    val pages = row(where, space(), before, after)
    pages.managedProperty().bind(pages.visibleProperty())
    val rest = label("", "small wrap")
    rest.managedProperty().bind(rest.visibleProperty())
    def open(change: FileChange, part: Int): Unit =
      place = (change, part)
      seen += place
      val all = parts(change)
      view.show(Difference.shown(all, part))
      where.setText(s"Part ${part + 1} of ${all.size}")
      pages.setVisible(all.size > 1)
      before.setDisable(part == 0)
      after.setDisable(part == all.size - 1)
      list.refresh()
      val left = answer.changes.filter(unread)
      rest.setText("Look at everything before you save. Still to open: " + left.take(3).map(_.name).mkString(", ") + (if left.size > 3 then s" and ${left.size - 3} more" else "") +
        (if left.exists(parts(_).size > 1) then ". A very long file has several parts." else ""))
      rest.setVisible(left.nonEmpty)
      Vector(ok, only).foreach(kind => dialog.getDialogPane.lookupButton(kind).setDisable(left.nonEmpty))
    before.setOnAction(_ => open(place._1, place._2 - 1))
    after.setOnAction(_ => open(place._1, place._2 + 1))
    list.getSelectionModel.selectedItemProperty().addListener((_, _, item) => if item != null then open(item, 0))
    list.getSelectionModel.select(0)
    list.setPrefSize(210, 300)
    list.setMinWidth(210)
    view.pane.setPrefSize(540, 300)
    HBox.setHgrow(view.pane, Priority.ALWAYS)
    // Long words scroll, so the buttons and the warning are always there.
    def scrolled(text: String, height: Double): Node =
      val words = label(text, "wrap soft")
      val scroll = ScrollPane(words)
      scroll.setFitToWidth(true)
      scroll.setMaxHeight(height)
      // As high as the text needs: a command must not hide below the edge. The guess sizes the window, the real height
      // of the wrapped text then corrects it.
      def high(needed: Double) = scroll.setMinHeight((needed + 4).min(height))
      high(text.linesIterator.map(line => 1 + line.length / 80).sum * 19.0)
      words.heightProperty.addListener((_, _, now) => high(math.ceil(now.doubleValue)))
      scroll
    if answer.text.nonEmpty then content.getChildren.add(scrolled(answer.text, 110))
    val kinds = Vector(
      answer.changes.count(change => change.before.isEmpty && change.after.nonEmpty) -> "new",
      answer.changes.count(change => change.before.nonEmpty && change.after.nonEmpty) -> "changed",
      answer.changes.count(_.after.isEmpty) -> "deleted").filter(_._1 > 0)
    content.getChildren.add(label(counted(answer.changes.size, "file") + ": " + kinds.map((number, what) => s"$number $what").mkString(", "), "row-title"))
    val gone = answer.changes.filter(_.after.isEmpty).map(_.name)
    if gone.nonEmpty then content.getChildren.add(label("Deleted: " + gone.take(8).mkString(", ") + (if gone.size > 8 then s" and ${gone.size - 8} more" else ""), "small wrap danger-text"))
    content.getChildren.addAll(HBox(10, list, view.pane), pages, rest)
    if answer.notes.nonEmpty then content.getChildren.add(scrolled(answer.notes.mkString("\n"), 70))
    val folder = target.fold(Workspace.free(home, idOf(answer)))(_.folder)
    val next = planned(answer, folder)
    val program = starts(next, folder)
    val follows = target.exists(live)
    val warnings = program.toVector.map {
      case Right(command) => s"“Save and check” starts this program on this computer, and it can do what you can do here:\n${PluginScript.shown(command)}"
      case Left(reason) => "The check cannot start the plugin: " + reason
    } ++ Option.when(follows)("aivrelon is being updated from this folder" + (if target.exists(open => updates.follows.contains(open.folder)) then "" else " by another Plugin Studio window") + ". “Save and check” sends it this version too" +
      (if next.exists(_.exists(_.level != PluginLevel.Simple)) then ", and aivrelon starts it there, where it can do what you can do." else ".") +
      " “Save only” starts no check and stops the updates first, so this version does not go there; press Try to go on with them.") ++
      Option.when(target.exists(open => updates.mayAsk(open.folder)))("aivrelon has not said yet what became of the version that it got before. If it is asking about it now, a yes there still installs that earlier version, whatever you choose here.") ++
      Option.when(target.exists(open => updates.unsettled(open.folder)))("aivrelon could not be told yet that the updates have ended. Studio tries again before it saves, and saves nothing when it fails.")
    if warnings.nonEmpty then
      val box = StackPane(scrolled(warnings.mkString("\n\n"), 150))
      box.getStyleClass.add("warning-box")
      content.getChildren.add(box)
    // Enter does nothing here: it must neither save files that nobody looked at nor throw the answer away.
    Vector(ok, only, ButtonType.CANCEL).foreach(kind => dialog.getDialogPane.lookupButton(kind).asInstanceOf[Button].setDefaultButton(false))
    dialog.setOnShown(_ => list.requestFocus())
    val chosen = dialog.showAndWait().orElse(ButtonType.CANCEL)
    if chosen == ok then Some(Decision(true, program.flatMap(_.toOption)))
    else if chosen == only then Some(Decision(false, None)) else None

  /** aivrelon gets what is saved in this folder, from here or from another Studio. */
  private def live(open: Workspace): Boolean = updates.follows.contains(open.folder) || updates.elsewhere(open.folder)

  private case class Decision(checks: Boolean, starts: Option[Vector[String]])

  private def idOf(answer: Answer): String =
    answer.changes.find(_.name == PluginManifest.fileName).flatMap(_.after)
      .flatMap("\"id\"\\s*:\\s*\"([a-z0-9][a-z0-9-]{0,62})\"".r.findFirstMatchIn(_).map(_.group(1))).getOrElse("my-plugin")

  /** False when nothing was saved. */
  private def apply(answer: Answer, asked: Outgoing, checks: Boolean, starts: Option[Vector[String]]): Boolean =
    import asked.*
    target match
      case Some(open) =>
        // The files may have changed while the question was open.
        fitting(answer, asked) match
          case Left(reason) =>
            refused(reason)
            false
          case Right(_) => Saving(open, answer.changes.map(change => change.name -> change.after.map(seen.get.bytes(change.name, _))), expected = seen.get.expected) match
            case Left(trouble) =>
              fail(trouble.headline, trouble.text)
              keptAside(trouble)
              // Nobody agreed to start files that may not fit together, or that were only to be saved.
              if !checks || trouble.lost.nonEmpty then allowed -= open.folder
              reopen(open)
              false
            case Right(steps) =>
              undo = steps
              undoButton.setVisible(true)
              reopen(open)
              // What was seen is allowed. If plugin.json names another program by now, the check asks again.
              starts.foreach(command => allowed += open.folder -> command)
              // Nobody agreed to start what was only saved, also when the command looks the same.
              if !checks then allowed -= open.folder
              if checks then checkSaved(open)
              true
      case None =>
        Try(Workspace.create(home, idOf(answer)) { folder =>
          Kit.addRules(folder)
          port.foreach(source => Porting.remember(folder, source.report))
          Saving(Workspace(folder), answer.changes.map(change => change.name -> change.after.map(Workspace.encode(_, None))))
            .left.foreach(trouble => throw IllegalStateException(trouble.text))
        }) match
          case Failure(error) =>
            fail("The plugin was not created", InBackground.message(error))
            false
          case Success(open) =>
            // What the person typed meanwhile is another idea.
            if port.isEmpty && idea.getText.trim == text.trim then idea.clear()
            port.foreach(source => forgetPort(source.folder))
            openPlugin(open)
            bubble("YOU", text, "user")
            bubble(kind.title.toUpperCase, answer.text, "assistant")
            earlier = Vector(text)
            showPayload()
            // Only the very program that was shown. If the folder got another name meanwhile, the check asks.
            starts.foreach(command => allowed += open.folder -> command)
            if checks then checkSaved(open)
            true

  /** The way to the only copy of a file must not go away with a dialog. */
  private def keptAside(trouble: Saving.Trouble): Unit = if trouble.lost.nonEmpty then project.foreach(open =>
    askWhole(open, s"${trouble.lost.mkString(", ")} could not be put back, so the files may not fit together. aivrelon takes nothing from here until you have looked at them." + Saving.earlier(open)))

  /** `ends`: before files are saved without starting anything. A check that runs could start the new script, and aivrelon could
    * install and start the new version. Both may take seconds to end, so the page waits and the window stays alive.
    */
  private def quiet(asked: Request, ends: Boolean)(done: Either[String, Unit] => Unit): Unit = for open <- project do
    if ends then checkAgain = None
    val stop = Option.when(ends && checking.get)(checkStop)
    updates.leave()
    busy.set(true)
    asking = Some(asked)
    settling.set(true)
    center.setDisable(true)
    say("Stopping what could start the new version…")
    InBackground {
      stop.foreach(_())
      updates.settled(open.folder)
    } { outcome =>
      busy.set(false)
      asking = None
      settling.set(false)
      center.setDisable(false)
      if !closed then
        if asked.stopped then
          giveBack(asked)
          say("The changes were not saved")
          checkWaiting()
        else if !project.contains(open) then
          giveBack(asked)
          say("You left that plugin before the changes were saved, so nothing was saved.")
        else done(outcome.fold(error => Left(InBackground.message(error)), identity).left.map(reason =>
          s"Nothing was saved: aivrelon could not be told to stop the updates, and it might start this version. $reason"))
    }

  /** Shows the open plugin as it is on disk now. An edit that is not saved stays, unless the person gave it up. */
  private def reopen(open: Workspace, all: Boolean = false): Unit =
    title.setText(open.name)
    if edited && !all then refreshFiles()
    else openFile(opened.filter(open.files.contains).getOrElse(PluginManifest.fileName))

  private def undoChanges(): Unit = for open <- project if undo.nonEmpty do
    val now = undo.map(step => step.name -> open.bytes(step.name)).toMap
    val newer = undo.filterNot(step => Saving.same(now(step.name), step.after)).map(_.name)
    // What Studio cannot show was never seen by the person, so it is not thrown away.
    val strange = newer.filter(name => open.state(name).fold(_ => true, _.isInstanceOf[FileState.Hidden]))
    val typed = opened.filter(name => edited && undo.exists(_.name == name)).toVector
    def list(names: Vector[String]) = names.map("•  " + _).mkString("\n")
    if strange.nonEmpty then fail("Nothing was undone", s"Another program replaced these files, and Studio cannot show what is in them now. Move them away first:\n${list(strange)}")
    else if newer.isEmpty && typed.isEmpty || ui.confirm("Undo the AI change?",
        (if newer.isEmpty then "" else s"These files were changed after the AI wrote them. The newer versions will be lost:\n${list(newer)}") +
          (if typed.isEmpty then "" else (if newer.isEmpty then "" else "\n\n") + s"What you wrote in ${typed.head} and did not save will be lost too."), "Undo", stage, danger = true)
    then revert(open, now, typed.nonEmpty)
  private def revert(open: Workspace, seen: Map[String, Option[Array[Byte]]], all: Boolean): Unit = Saving.undo(open, undo, expected = seen.get) match
    case Left(trouble) =>
      fail(if trouble.headline == "Nothing was saved" then "Nothing was undone" else trouble.headline, trouble.text)
      keptAside(trouble)
      reopen(open)
    case Right(left) =>
      undo = Vector.empty
      undoButton.setVisible(false)
      reopen(open, all)
      bubble("STUDIO", "The last AI change was undone." + (if left.isEmpty then "" else " These folders could not be made or removed as before: " + left.mkString(", ")), "system")
      showReport(None)

object StudioWindow:
  /** A check, the files that it was about and what was in them. */
  private final class Checked(val report: PluginCheck.Report, val files: Workspace.Look):
    def digest: Option[Map[String, String]] = files.digest

  private val repair = "Fix the problems from the last check."
  private val newer = "The files changed since the last check. Press Check first."
  private val maxSent = 5000000L

  /** Everything that one request sends: what the person can look at and what leaves this computer are the same. */
  private case class Outgoing(text: String, target: Option[Workspace], /** As it lay on the disk. */ disk: Option[Snapshot], seen: Option[Snapshot], kind: Ai, port: Option[PortSource], prompt: String)
  /** What the AI was asked. Without `ready` its files are still being read. */
  private final class Request(val text: String, val target: Option[Workspace], /** Its words are kept with the source. */ val ports: Boolean = false, val ready: Option[Outgoing] = None):
    var stopped = false
    /** It stands among the earlier requests. */
    var remembered = false
    def sent: Boolean = ready.nonEmpty

  /** The look of aivrelon plus a few rules of Studio. Windows has no Menlo. */
  def styles: Vector[String] = Vector("/styles.css", "/studio.css").map { name =>
    val css = String(getClass.getResourceAsStream(name).readAllBytes(), "UTF-8")
    val fitting = if PlatformTools.windows then css.replace("\"Menlo\"", "\"Consolas\"") else if PlatformTools.linux then css.replace("\"Menlo\"", "\"Monospaced\"") else css
    "data:text/css;charset=UTF-8;base64," + java.util.Base64.getEncoder.encodeToString(fitting.getBytes("UTF-8"))
  }
