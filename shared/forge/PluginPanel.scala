package forge

import com.google.gson.{JsonObject, JsonPrimitive}
import javafx.scene.Node
import javafx.scene.control.*
import javafx.scene.input.{KeyCode, KeyEvent}
import javafx.scene.layout.*
import scala.collection.mutable

enum PanelItem:
  case Text(text: String, style: String)
  case Button(id: String, text: String, primary: Boolean)
  case Field(id: String, label: String, value: String)
  case Rows(id: String, rows: Vector[(String, String)])
  case Table(columns: Vector[String], rows: Vector[Vector[String]])
  case Switch(id: String, label: String, on: Boolean)
  case Slider(id: String, label: String, min: Double, max: Double, value: Double)

/** A panel is data, so it always wears the style and theme of aivrelon. */
case class PluginPanel(title: String, items: Vector[PanelItem])

object PluginPanel:
  val types: Vector[String] = PluginFormat.items.map(_.name)
  val styles: Vector[String] = Vector("normal", "title", "muted", "code", "warning")

  def parse(json: JsonObject): Either[Vector[PluginProblem], PluginPanel] =
    val problems = mutable.ArrayBuffer.empty[PluginProblem]
    val reader = PluginManifest.Reader(json, "", problems)
    reader.only(PluginFormat.actions.map(_._1).find(_.name == "panel").get.keys)
    val items = reader.objects("items").map(item)
    val ids = items.collect {
      case PanelItem.Button(id, _, _)       => id
      case PanelItem.Field(id, _, _)        => id
      case PanelItem.Rows(id, _)            => id
      case PanelItem.Switch(id, _, _)       => id
      case PanelItem.Slider(id, _, _, _, _) => id
    }
    ids.diff(ids.distinct).distinct.foreach(id => reader.fail("items", s"\"$id\" is used more than once."))
    val panel = PluginPanel(if items.isEmpty then "" else reader.text("title", 60), items)
    if problems.isEmpty then Right(panel) else Left(problems.toVector.distinct)

  private def item(reader: PluginManifest.Reader): PanelItem =
    val kind = reader.text("type")
    PluginFormat.items.find(_.name == kind).foreach(shape => reader.only(shape.keys))
    kind match
      case "text" =>
        val style = reader.optional("style").getOrElse("normal")
        reader.oneOf("style", style, styles)
        PanelItem.Text(reader.plain("text", 10000), style)
      case "button" =>
        PanelItem.Button(reader.text("id", 100), reader.text("text", 100), reader.flag("primary"))
      case "field" =>
        PanelItem.Field(reader.text("id", 100), reader.text("label", 100), reader.plain("value", 10000))
      case "list" =>
        PanelItem.Rows(
          reader.text("id", 100),
          reader.objects("rows", 500).map { row =>
            row.only(Vector("id", "text"))
            (row.text("id", 1000), row.text("text", 1000))
          }
        )
      case "table" =>
        PanelItem.Table(reader.texts("columns", 20), reader.tables("rows", 500))
      case "switch" =>
        PanelItem.Switch(reader.text("id", 100), reader.text("label", 100), reader.flag("on"))
      case "slider" =>
        val min = reader.decimal("min", 0)
        val max = reader.decimal("max", 100)
        if min >= max then reader.fail("max", "It must be greater than \"min\".")
        PanelItem.Slider(
          reader.text("id", 100),
          reader.text("label", 100),
          min,
          max,
          reader.decimal("value", min).max(min).min(max.max(min))
        )
      case found =>
        if found.nonEmpty then reader.oneOf("type", found, types)
        PanelItem.Text("", "normal")

/** Draws a panel. `event` receives the control, its value and the values of all controls. */
final class PluginPanelView(event: (String, Option[JsonPrimitive], JsonObject) => Unit):
  import Ui.*
  private val body = VBox(10)
  body.getStyleClass.add("side-view")
  private val title = label("", "pane-title")
  private val scroll = ScrollPane(body)
  scroll.setFitToWidth(true)
  scroll.getStyleClass.add("plain-scroll")
  private val header = row(title, space())
  header.getStyleClass.add("pane-header")
  VBox.setVgrow(scroll, Priority.ALWAYS)
  val node: VBox = VBox(header, scroll)
  VBox.setVgrow(node, Priority.ALWAYS)

  /** Everything that can hold the keyboard focus, buttons and lists included. */
  private var parts = Map.empty[String, Control]
  private var shown = Option.empty[PluginPanel]
  private var controls = Map.empty[String, (PanelItem, Control, () => JsonPrimitive)]

  /** Keeps what the user is typing: a new value from the script wins only when the script really changed it. */
  def show(panel: PluginPanel): Unit = if !shown.contains(panel) then
    val before = controls
    // Asked of the scene: `isFocused` is false while another program is in front, and the place would be lost then.
    val focused = parts.find((_, control) => Option(control.getScene).exists(_.getFocusOwner == control))
    parts = Map.empty
    val position = scroll.getVvalue
    controls = Map.empty
    title.setText(panel.title)
    body.getChildren.setAll(panel.items.map(item => draw(item, before))*)
    shown = Some(panel)
    focused.foreach { (id, old) =>
      parts.get(id).foreach { control =>
        // A field selects all its text when its skin appears, and the next letter would erase it. So the skin comes first.
        control.applyCss()
        control.requestFocus()
        (old, control) match
          case (old: TextField, field: TextField) =>
            field.selectRange(old.getAnchor.min(field.getLength), old.getCaretPosition.min(field.getLength))
          case _ => ()
      }
    }
    javafx.application.Platform.runLater(() => scroll.setVvalue(position))

  private def fire(id: String, value: Option[JsonPrimitive]): Unit =
    val values = JsonObject()
    controls.foreach { case (id, (_, _, read)) => values.add(id, read()) }
    event(id, value, values)

  private def draw(item: PanelItem, before: Map[String, (PanelItem, Control, () => JsonPrimitive)]): Node = item match
    case PanelItem.Text(text, style) =>
      label(
        text,
        "wrap " +
          (style match
            case "title"   => "row-title"
            case "muted"   => "muted small"
            case "code"    => "plugin-code"
            case "warning" => "danger-text"
            case _         => "soft")
      )
    case PanelItem.Button(id, text, primary) =>
      val b = button(text, if primary then "primary-button" else "")(fire(id, None))
      b.setMnemonicParsing(false)
      b.setMinWidth(0)
      parts += id -> b
      b
    case field @ PanelItem.Field(id, title, value) =>
      val input = TextField(before.get(id).collect { case (PanelItem.Field(_, _, `value`), old: TextField, _) =>
        old.getText
      }.getOrElse(value))
      input.setOnAction(_ => fire(id, Some(JsonPrimitive(input.getText))))
      parts += id -> input
      controls += id -> (field, input, () => JsonPrimitive(input.getText))
      Ui.field(title, input)
    case switch @ PanelItem.Switch(id, title, on) =>
      val check = CheckBox(title)
      check.setMnemonicParsing(false)
      check.setWrapText(true)
      check.setSelected(before.get(id).collect { case (PanelItem.Switch(_, _, `on`), old: CheckBox, _) =>
        old.isSelected
      }.getOrElse(on))
      check.setOnAction(_ => fire(id, Some(JsonPrimitive(check.isSelected))))
      parts += id -> check
      controls += id -> (switch, check, () => JsonPrimitive(check.isSelected))
      check
    case item @ PanelItem.Slider(id, title, min, max, value) =>
      val start = before.get(id).collect { case (PanelItem.Slider(_, _, `min`, `max`, `value`), old: Slider, _) =>
        old.getValue
      }.getOrElse(value)
      val slider = Slider(min, max, start)
      // Whole numbers for ordinary ranges, fractions for small ones.
      def rounded: Double =
        if max - min >= 5 then slider.getValue.round.toDouble else (slider.getValue * 100).round / 100.0
      def primitive: JsonPrimitive =
        if rounded == rounded.round then JsonPrimitive(rounded.round) else JsonPrimitive(rounded)
      val amount = label(primitive.getAsString, "small")
      var sent = primitive
      def settle(): Unit = if !slider.isValueChanging && primitive != sent then
        sent = primitive
        fire(id, Some(sent))
      slider.setAccessibleText(title)
      slider.valueProperty().addListener((_, _, _) => amount.setText(primitive.getAsString))
      slider.setOnMouseReleased(_ => settle())
      slider.setOnKeyReleased(_ => settle())
      parts += id -> slider
      controls += id -> (item, slider, () => primitive)
      VBox(5, row(label(title, "field-label"), space(), amount), slider)
    case PanelItem.Rows(id, rows) =>
      val list = ListView[(String, String)]()
      list.getItems.setAll(rows*)
      list.setFixedCellSize(28)
      parts += id -> list
      list.setPrefHeight(rows.size.max(1).min(14) * 28 + 4)
      list.setPlaceholder(label("Nothing here", "muted small"))
      list.setCellFactory(_ =>
        new ListCell[(String, String)]:
          override protected def updateItem(item: (String, String), empty: Boolean): Unit =
            super.updateItem(item, empty)
            setText(if empty || item == null then null else item._2.linesIterator.nextOption().getOrElse(""))
            setTooltip(if empty || item == null then null else Tooltip(item._2))
      )
      def choose(): Unit =
        Option(list.getSelectionModel.getSelectedItem).foreach((row, _) => fire(id, Some(JsonPrimitive(row))))
      list.setOnMouseClicked(_ => choose())
      list.addEventHandler(KeyEvent.KEY_PRESSED, e => if e.getCode == KeyCode.ENTER then choose())
      list
    case PanelItem.Table(columns, rows) =>
      val table = TableView[Vector[String]]()
      columns.zipWithIndex.foreach { (name, index) =>
        val column = TableColumn[Vector[String], String](name)
        column.setCellValueFactory(cell =>
          javafx.beans.property.ReadOnlyStringWrapper(cell.getValue.applyOrElse(index, _ => ""))
        )
        table.getColumns.add(column)
      }
      table.getItems.setAll(rows*)
      table.setFixedCellSize(28)
      table.setPrefHeight(rows.size.max(1).min(12) * 28 + 34)
      table.setPlaceholder(label("Nothing here", "muted small"))
      table.setColumnResizePolicy(TableView.CONSTRAINED_RESIZE_POLICY_FLEX_LAST_COLUMN)
      table
