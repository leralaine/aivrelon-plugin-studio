package studio

import forge.*
import forge.Ui.*
import javafx.application.Platform
import javafx.collections.FXCollections
import javafx.geometry.Insets
import javafx.scene.control.*
import javafx.scene.layout.{Priority, Region, VBox}
import javafx.stage.Stage

/** The window where the person adds an AI of their own. */
final class AiDialog(ui: Ui, owner: Stage, secrets: Secrets, load: () => Vector[Ai.Server], save: (Vector[Ai.Server], Option[Ai]) => Unit):
  private val fresh = "+ New AI"

  def open(chosen: Option[Ai.Server]): Unit =
    val names = ComboBox[String]()
    val name = TextField()
    val place = ComboBox[String](FXCollections.observableArrayList(Ai.known.map(_._1)*))
    val base = TextField()
    val key = PasswordField()
    val model = ComboBox[String]()
    val message = label("", "muted small wrap")
    message.setMinHeight(Region.USE_PREF_SIZE)
    var window: Stage = null
    names.setMaxWidth(Double.MaxValue)
    names.setAccessibleText("AI to change")
    name.setPromptText("For example: Gemini")
    name.setAccessibleText("Name")
    place.setPromptText("Known servers")
    place.setAccessibleText("Known servers")
    base.setPromptText("https://…/v1")
    base.setAccessibleText("Address")
    key.setAccessibleText("Key")
    model.setEditable(true)
    model.setMaxWidth(Double.MaxValue)
    model.setAccessibleText("Model")
    def current: Option[Ai.Server] = load().find(_.name == names.getValue)
    /** The typed key, else the saved one when the address is still the same. */
    def usedKey(address: String, typed: String, saved: Option[Ai.Server]): Option[String] =
      if typed.nonEmpty then Some(typed) else saved.filter(_.base == address).flatMap(server => secrets.read(server.base))
    def address: String = base.getText.trim.stripSuffix("/")
    def show(server: Option[Ai.Server]): Unit =
      name.setText(server.fold("")(_.name))
      base.setText(server.fold("")(_.base))
      key.clear()
      key.setPromptText(if server.nonEmpty then "Leave empty to keep the saved key" else "Only if the server asks for one")
      model.getItems.clear()
      model.setValue(server.fold("")(_.model))
      model.getEditor.setText(server.fold("")(_.model))
      message.setText("The key stays in the protected store of your system and goes only to this address.")
    names.getItems.setAll((fresh +: load().map(_.name))*)
    names.setValue(chosen.fold(fresh)(_.name))
    names.setOnAction(_ => show(current))
    show(chosen)
    place.setOnAction(_ => Ai.known.find(_._1 == place.getValue).foreach { (title, url) =>
      if name.getText.isBlank || Ai.known.exists(_._1 == name.getText) then name.setText(title)
      base.setText(url)
      model.getItems.clear()
    })

    def usable(work: Option[String] => Unit): Unit =
      val typed = key.getText.trim
      if typed.nonEmpty && !Secrets.valid(typed) then message.setText("This key has characters that no key has. Copy it again.")
      else
        val (url, saved) = (address, current)
        message.setText("Connecting…")
        InBackground(usedKey(url, typed, saved))(found => work(found.toOption.flatten))
    val find = button("Load models") {
      val url = address
      usable(secret => InBackground(LocalAI.remoteModels(url, secret)) { found =>
        if url == address then found.toEither match
          case Left(error) => message.setText(plain(error))
          case Right(models) =>
            val before = model.getEditor.getText
            model.getItems.setAll(models*)
            val now = models.find(_ == before).orElse(if before.isBlank then models.headOption else None).getOrElse(before)
            model.setValue(now)
            model.getEditor.setText(now)
            message.setText(if models.isEmpty then "Connected, but the server has no models" else s"Connected. ${models.size} model${if models.size == 1 then "" else "s"}, choose one.")
      })
    }
    val test: Button = button("Test")(())
    test.setOnAction(_ => Ai.checked(if name.getText.isBlank then "Test" else name.getText, address, model.getEditor.getText, Vector.empty) match
      case Left(reason) => message.setText(reason)
      case Right(server) => usable { secret =>
        test.setDisable(true)
        message.setText("Waiting for an answer…")
        LocalAI.remotePrompt(server.base, server.model, "Answer with one word: ready", () => secret, 60000).result.whenComplete((result, error) => Platform.runLater { () =>
          test.setDisable(false)
          message.setText(if error != null then plain(error) else "It works. The answer: " + result.stdout.trim.take(80))
        })
      })
    val add = button("Save and use", "primary-button") {
      val before = current
      val others = load().filterNot(before.contains)
      val typed = key.getText.trim
      if typed.nonEmpty && !Secrets.valid(typed) then message.setText("This key has characters that no key has. Copy it again.")
      else Ai.checked(name.getText, address, model.getEditor.getText, others) match
        case Left(reason) => message.setText(reason)
        case Right(server) =>
          InBackground {
            val kept = typed.isEmpty || secrets.write(server.base, typed)
            before.filter(old => old.base != server.base && !others.exists(_.base == old.base)).foreach(old => secrets.forget(old.base))
            kept
          } { kept =>
            save(others :+ server, Some(server))
            window.close()
            if !kept.getOrElse(false) then
              ui.error("The key was not saved", "This system has no protected store that Studio can use. The key works until you close Studio.", owner)
          }
    }
    val remove = button("Remove")(current.foreach { server =>
      if ui.confirm(s"Remove ${server.name}?", "Its address and its key are removed from this computer.", "Remove", window, danger = true) then
        val rest = load().filterNot(_ == server)
        if !rest.exists(_.base == server.base) then InBackground(secrets.forget(server.base))(_ => ())
        save(rest, None)
        window.close()
    })
    remove.disableProperty().bind(names.valueProperty().isEqualTo(fresh))
    val address1 = row(base, place)
    javafx.scene.layout.HBox.setHgrow(base, Priority.ALWAYS)
    val models = row(model, find)
    javafx.scene.layout.HBox.setHgrow(model, Priority.ALWAYS)
    val space1 = Region()
    VBox.setVgrow(space1, Priority.ALWAYS)
    val content = VBox(12, label("Your own AI", "window-title"), label("Any server that speaks the usual OpenAI protocol: a model on this computer or a service on the internet.", "muted small wrap"),
      field("AI", names), field("Name", name), field("Address", address1), field("Key", key), field("Model", models), message, space1,
      row(remove, space(), test, button("Cancel")(window.close()), add))
    content.setPadding(Insets(4, 0, 0, 0))
    window = ui.window("Your own AI", content, 560, 540, owner)
    window.show()

  private def plain(error: Throwable): String = Option(InBackground.message(error)).getOrElse("The server did not answer.").stripPrefix("requirement failed: ")
