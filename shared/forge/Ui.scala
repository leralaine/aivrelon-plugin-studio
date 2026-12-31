package forge

import javafx.geometry.Pos
import javafx.scene.{Node, Parent, Scene}
import javafx.scene.control.*
import javafx.scene.layout.*
import javafx.scene.shape.SVGPath
import javafx.stage.{Modality, Stage, Window}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

/** The one place that builds controls and secondary windows, so every screen shares the same look. */
object Ui:
  /** Does `action` when the window a part was put into is closed. */
  def whenClosed(part: javafx.scene.Node)(action: => Unit): Unit =
    part.sceneProperty.addListener((_, _, scene) =>
      if scene != null then
        scene.windowProperty.addListener((_, _, window) =>
          if window != null then window.addEventHandler(javafx.stage.WindowEvent.WINDOW_HIDDEN, _ => action)
        )
    )

  /** Makes a dialog no higher than `most`: what does not fit scrolls, the buttons stay. */
  private[forge] def hold(pane: DialogPane, most: Double): Unit =
    pane.applyCss()
    pane.layout()
    if pane.prefHeight(pane.getPrefWidth) > most then
      val content = pane.getContent
      pane.setContent(null)
      val scroll = ScrollPane(content)
      scroll.setFitToWidth(true)
      scroll.setMinHeight(0)
      pane.setMinHeight(0)
      pane.setMaxHeight(most)
      pane.setPrefHeight(most)
      pane.setContent(scroll)

  /** Text as the window draws it. JavaFX draws "…" in its System font at 13 and 14 points as two dots ("Rename..");
    * three periods it draws as three (aivrelon-137, a test counts the dots). The menu of the Mac draws its own text.
    */
  def shown(text: String): String = if text == null then null else text.replace("…", "...")

  def label(text: String, classes: String = ""): Label =
    val l = Label(shown(text))
    l.getStyleClass.addAll(classes.split(" ").filter(_.nonEmpty)*)
    if classes.contains("wrap") then
      l.setWrapText(true)
      l.setMinHeight(Region.USE_PREF_SIZE)
    l
  def button(text: String, classes: String = "")(action: => Unit): Button =
    val b = Button(shown(text))
    // Names of files and methods stand on buttons: an underscore in them is a letter, not a keyboard shortcut.
    b.setMnemonicParsing(false)
    b.getStyleClass.addAll(classes.split(" ").filter(_.nonEmpty)*)
    b.setMinWidth(Region.USE_PREF_SIZE)
    b.setOnAction(_ => action)
    b
  def iconButton(title: String, glyph: String)(action: => Unit): Button =
    val b = button("", "icon-button")(action)
    b.setGraphic(icon(glyph))
    b.setTooltip(Tooltip(title))
    b.setAccessibleText(title)
    b
  def grow[A <: Node](n: A): A =
    HBox.setHgrow(n, Priority.ALWAYS)
    n
  def space(): Region = grow(Region())
  def row(nodes: Node*): HBox =
    val h = HBox(8, nodes*)
    h.setAlignment(Pos.CENTER_LEFT)
    h
  def field(title: String, control: Node): VBox = VBox(5, label(title, "field-label"), control)
  def item(title: String, disabled: Boolean = false)(action: => Unit): MenuItem =
    val m = MenuItem(shown(title))
    m.setMnemonicParsing(false)
    m.setDisable(disabled)
    m.setOnAction(_ => action)
    m

  /** Same header for every side panel. */
  def paneHeader(title: String, actions: Node*): HBox =
    val h = row((Vector(label(title, "pane-title"), space()) ++ actions)*)
    h.getStyleClass.add("pane-header")
    h

  def icon(key: String): SVGPath =
    val path = SVGPath()
    path.setContent(key match
      case "project"  => "M2 7 L12 1 L22 7 L12 13 Z M2 12 L12 18 L22 12 M2 17 L12 23 L22 17"
      case "database" => "M3 5 C3 0 21 0 21 5 C21 10 3 10 3 5 V19 C3 24 21 24 21 19 V5 M3 12 C3 17 21 17 21 12"
      case "docker"   => "M3 2 H10 V9 H3 Z M14 2 H21 V9 H14 Z M3 13 H10 V20 H3 Z M14 13 H21 V20 H14 Z"
      case "build"    => "M2 19 L13 8 Q12 1 20 2 L16 6 L19 9 L23 5 Q24 13 16 12 L6 23 Z"
      case "ai"    => "M10 3 Q11 12 19 13 Q11 14 10 23 Q9 14 1 13 Q9 12 10 3 Z M20 1 V7 M17 4 H23 M20 18 V22 M18 20 H22"
      case "run"   => "M5 3 L20 12 L5 21 Z"
      case "debug" =>
        "M6 9 Q12 2 18 9 V16 C18 24 6 24 6 16 Z M9 6 L7 2 M15 6 L17 2 M2 7 L6 11 H18 L22 7 M2 14 H6 M18 14 H22 M2 21 L6 17 M18 17 L22 21"
      case "search"   => "M17 10 A7.5 7.5 0 1 1 2 10 A7.5 7.5 0 1 1 17 10 M15 16 L22 23"
      case "close"    => "M3 3 L15 15 M3 15 L15 3"
      case "send"     => "M4 12 L12 4 L20 12 M12 4 V21"
      case "dotnet"   => "M10 7.5 A5.5 5.5 0 1 0 10 16.5 M15 7 L14 17 M20 7 L19 17 M12.5 10 H22 M12 14 H21.5"
      case "node"     => "M12 1 L22 7 V17 L12 23 L2 17 V7 Z M8 17 V8 L16 16 V7"
      case "folder"   => "M1 3 H7 L10 6 H17 V15 H1 Z"
      case "terminal" => "M2 3 H22 V21 H2 Z M6 8 L10 12 L6 16 M13 16 H18"
      case "vcs"      =>
        "M9 4 A3 3 0 1 1 3 4 A3 3 0 1 1 9 4 M9 20 A3 3 0 1 1 3 20 A3 3 0 1 1 9 20 M21 7 A3 3 0 1 1 15 7 A3 3 0 1 1 21 7 M6 7 V17 M18 10 C18 14 12 13 6 17"
      case "refresh" => "M14 8 A6 6 0 1 1 12 3.5 M12 0 V4 H8"
      case "more"    => "M3 8 H3.2 M8 8 H8.2 M13 8 H13.2"
      case "agents" => "M5 4 A3 3 0 1 1 4.9 4 M19 4 A3 3 0 1 1 18.9 4 M1 18 C1 11 11 11 11 18 M13 18 C13 11 23 11 23 18"
      // A line of a recording with a mark where it stops; a clock looked like history.
      case "flight" => "M1 12 H5 L8 5 L12 19 L15 9 L17 12 H20 M23 12 A1.6 1.6 0 1 1 19.8 12 A1.6 1.6 0 1 1 23 12"
      // Services as dots joined by lines; Workflows keeps the boxes of steps.
      case "map" =>
        "M7 5 A2.5 2.5 0 1 1 2 5 A2.5 2.5 0 1 1 7 5 M22 5 A2.5 2.5 0 1 1 17 5 M14.5 19 A2.5 2.5 0 1 1 9.5 19 A2.5 2.5 0 1 1 14.5 19 M7 5 H17 M5.5 7 L10.5 17 M18.5 7 L13.5 17"
      case "workflow" => "M2 9 H7 V15 H2 Z M17 2 H22 V8 H17 Z M17 16 H22 V22 H17 Z M7 12 H12 V5 H17 M12 12 V19 H17"
      case "tasks"    => "M2 5 L4 7 L8 3 M11 5 H22 M2 12 L4 14 L8 10 M11 12 H22 M3 19 H7 M11 19 H22"
      case "plus"     => "M8 2 V14 M2 8 H14"
      case "minus"    => "M2 8 H14"
      case _          =>
        "M2 6 H6 M10 6 H22 M2 17 H14 M18 17 H22 M10 6 A2.5 2.5 0 1 1 5 6 A2.5 2.5 0 1 1 10 6 M19 17 A2.5 2.5 0 1 1 14 17 A2.5 2.5 0 1 1 19 17")
    path.getStyleClass.addAll("line-icon", "icon-" + key)
    path

final class Ui(main: () => Parent):
  import Ui.*
  private val open = mutable.LinkedHashSet.empty[Parent]

  /** Every themed root on screen; secondary windows follow theme changes live. */
  def roots: Vector[Parent] = main() +: open.toVector
  private def adopt(pane: Region): Unit =
    val source = main()
    pane.getStyleClass.addAll(source.getStyleClass.asScala.filter(c =>
      c != "root" && !pane.getStyleClass.contains(c)
    ).toSeq*)
    pane.setStyle(source.getStyle)
    open += pane
  private def top(owner: Window): Window = Option(owner).getOrElse(
    Window.getWindows.asScala.collect { case s: Stage if s.isFocused => s }.headOption.getOrElse(
      main().getScene.getWindow
    )
  )

  def window(title: String, content: Region, width: Double, height: Double, owner: Window = null): Stage =
    val stage = Stage()
    stage.initOwner(top(owner))
    stage.initModality(Modality.WINDOW_MODAL)
    stage.setTitle("aivrelon · " + title)
    adopt(content)
    content.getStyleClass.add("window-body")
    val screen = javafx.stage.Screen.getPrimary.getVisualBounds
    val (shownWidth, shownHeight) = WindowSize.dialog(width, height, screen.getWidth, screen.getHeight)
    val scene = Scene(content, shownWidth, shownHeight)
    scene.getStylesheets.setAll(main().getScene.getStylesheets)
    scene.addEventHandler(
      javafx.scene.input.KeyEvent.KEY_PRESSED,
      e =>
        if e.getCode == javafx.scene.input.KeyCode.ESCAPE && !e.isConsumed then stage.close()
    )
    stage.setScene(scene)
    stage.setOnHidden(_ => open -= content)
    stage

  def dialog(
    title: String,
    headline: String,
    content: Node,
    width: Double,
    owner: Window,
    buttons: ButtonType*
  ): Dialog[ButtonType] =
    val d = Dialog[ButtonType]()
    d.initOwner(top(owner))
    d.initModality(Modality.WINDOW_MODAL)
    d.setTitle("aivrelon · " + title)
    val pane = d.getDialogPane
    pane.getStylesheets.addAll(main().getScene.getStylesheets)
    adopt(pane)
    pane.setPrefWidth(width)
    pane.setMinHeight(Region.USE_PREF_SIZE)
    val head = label(headline, "window-title wrap")
    pane.setContent(VBox(12, head, content))
    pane.getButtonTypes.setAll(buttons*)
    // A long text scrolls, so that the buttons stay on the screen.
    d.addEventHandler(
      DialogEvent.DIALOG_SHOWING,
      _ => Ui.hold(pane, WindowSize.dialog(width, Double.MaxValue, width, screenHeight(d.getOwner))._2)
    )
    d.setOnHidden(_ => open -= pane)
    d

  private def screenHeight(owner: Window): Double =
    import javafx.stage.Screen
    val screens = Option(owner).filterNot(_.getX.isNaN).toVector.flatMap(window =>
      Screen.getScreensForRectangle(window.getX, window.getY, window.getWidth.max(1), window.getHeight.max(1)).asScala
    )
    screens.headOption.getOrElse(Screen.getPrimary).getVisualBounds.getHeight

  def choose(
    headline: String,
    text: String,
    buttons: Vector[ButtonType],
    owner: Window = null,
    danger: Boolean = false
  ): ButtonType =
    val body = label(text, "wrap soft")
    val d = dialog("Confirm", headline, body, 440, owner, buttons*)
    if danger then
      buttons.find(_.getButtonData == ButtonBar.ButtonData.OK_DONE).foreach { b =>
        d.getDialogPane.lookupButton(b).getStyleClass.add("danger-button")
      }
      // Enter must not destroy anything: it answers with the harmless button.
      calm(d, buttons)
    d.showAndWait().orElse(ButtonType.CANCEL)

  /** Makes Cancel the button that Enter presses and that has the focus at first. */
  def calm(dialog: Dialog[ButtonType], buttons: Seq[ButtonType]): Unit =
    val found = buttons.flatMap(kind =>
      dialog.getDialogPane.lookupButton(kind) match
        case button: Button => Some(kind -> button)
        case _              => None
    )
    found.find(_._1.getButtonData.isCancelButton).foreach { (_, cancel) =>
      found.foreach((_, button) => button.setDefaultButton(button eq cancel))
      dialog.addEventHandler(DialogEvent.DIALOG_SHOWN, _ => cancel.requestFocus())
    }
  def confirm(headline: String, text: String, action: String, owner: Window = null, danger: Boolean = false): Boolean =
    val ok = ButtonType(action, ButtonBar.ButtonData.OK_DONE)
    choose(headline, text, Vector(ButtonType.CANCEL, ok), owner, danger) == ok
  def error(headline: String, text: String, owner: Window = null): Unit =
    val d = dialog("Problem", headline, label(text, "wrap soft"), 480, owner, ButtonType.CLOSE)
    d.show()
  def prompt(headline: String, hint: String, action: String, initial: String = "", note: String = ""): Option[String] =
    val input = TextField(initial)
    input.setPromptText(hint)
    val ok = ButtonType(action, ButtonBar.ButtonData.OK_DONE)
    val content = if note.isEmpty then input else VBox(10, label(note, "muted small wrap"), input)
    val d = dialog(headline, headline, content, if note.isEmpty then 420 else 520, null, ButtonType.CANCEL, ok)
    d.getDialogPane.lookupButton(ok).disableProperty().bind(input.textProperty().isEmpty)
    d.setOnShown(_ => { input.requestFocus(); input.selectAll() })
    Option.when(d.showAndWait().orElse(ButtonType.CANCEL) == ok)(input.getText.trim).filter(_.nonEmpty)

/** Runs work away from the interface thread and returns the outcome to it. */
object InBackground:
  def apply[A](work: => A)(done: scala.util.Try[A] => Unit): Unit =
    Threads.io(() =>
      val outcome = scala.util.Try(work)
      javafx.application.Platform.runLater(() => done(outcome))
    )
    ()
  def message(e: Throwable): String =
    Problems.text(e).replace("requirement failed: ", "")

/** Read-only text with coloured added and removed lines. */
final class DiffView:
  private val area = org.fxmisc.richtext.CodeArea()
  area.setEditable(false)
  area.getStyleClass.addAll("code-area", "diff-view")
  area.setAccessibleText("Changes")
  val pane: VBox = VBox(org.fxmisc.flowless.VirtualizedScrollPane(area))
  pane.getStyleClass.add("diff-shell")
  pane.getChildren.forEach(n => VBox.setVgrow(n, Priority.ALWAYS))
  def show(text: String, colour: Boolean = true): Unit =
    val shown = if text.length > 400000 then text.take(400000) + "\n… truncated" else text
    area.replaceText(shown.stripSuffix("\n").replace("\r", ""))
    if colour then
      (0 until area.getParagraphs.size()).foreach { i =>
        val l = area.getParagraph(i).getText
        val style = if l.startsWith("+") && !l.startsWith("+++") then "diff-add"
        else if l.startsWith("-") && !l.startsWith("---") then "diff-del"
        else if l.startsWith("@@") then "diff-hunk"
        else if l.startsWith("! architecture:") then "diff-mark" else ""
        if style.nonEmpty then area.setParagraphStyle(i, java.util.Collections.singleton(style))
      }
    area.moveTo(0)
    area.requestFollowCaret()
