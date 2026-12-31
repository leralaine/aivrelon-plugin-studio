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
final class AiDialog(ui: Ui, owner: Stage, secrets: Secrets, registry: Ai.Registry, changed: Option[Ai] => Unit):
  private def load(): Vector[Ai.Server] = registry.load()
  private val fresh = "+ New AI"

  def open(chosen: Option[Ai.Server], over: javafx.stage.Window = owner): Unit =
    val names = ComboBox[String]()
    val name = TextField()
    val place = ComboBox[String](FXCollections.observableArrayList(Ai.known.map(_._1)*))
    val base = TextField()
    val key = PasswordField()
    val model = ComboBox[String]()
    val message = label("", "muted small wrap")
    message.setMinHeight(Region.USE_PREF_SIZE)
    /** Whose key it is too. It follows the address. */
    val shared = label("", "small wrap")
    shared.setMinHeight(Region.USE_PREF_SIZE)
    shared.managedProperty().bind(shared.textProperty().isNotEmpty)
    var window: Stage = null
    /** Grows with every change of the fields: an answer about other values than those on the screen says nothing. */
    var turn = 0
    /** The address that the typed key was meant for. */
    var keyFor = ""
    var committing = false
    /** The test that goes on: it ends with the window. */
    var testing = Option.empty[forge.AiRequest]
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
    /** The record that the fields began with: another Studio may have changed it since. */
    var begun = Option.empty[Ai.Server]
    def current: Option[Ai.Server] = load().find(_.name == names.getValue)
    /** The key that a request to this address would have: the typed one, else the one that is saved for it. */
    def usedKey(address: String, typed: String): Option[String] = if typed.nonEmpty then Some(typed) else secrets.read(address)
    /** Others that use the same address: they have one key together. */
    def sharing(address: String): Vector[String] = load().filter(server => server.base == address && server.name != names.getValue).map(_.name)
    def address: String = base.getText.trim.stripSuffix("/")
    /** A key goes only to the whole address that it was typed for: one server may serve many owners by their paths. One
      * that was typed before the address belongs to the first.
      */
    def ownKey(): Boolean =
      if key.getText.nonEmpty && keyFor.isEmpty && address.nonEmpty then keyFor = address
      val fine = key.getText.isEmpty || keyFor == address
      if !fine then
        key.clear()
        message.setText("The address is another one now, so the key was removed. Type the key for this one.")
      fine
    /** What was typed for the other servers of the list, without the keys. */
    val drafts = scala.collection.mutable.HashMap.empty[String, (String, String, String)]
    def show(server: Option[Ai.Server]): Unit =
      begun = server
      name.setText(server.fold("")(_.name))
      base.setText(server.fold("")(_.base))
      key.clear()
      key.setPromptText(if server.nonEmpty then "Leave empty to keep the saved key" else "Only if the server asks for one")
      model.getItems.clear()
      model.setValue(server.fold("")(_.model))
      model.getEditor.setText(server.fold("")(_.model))
      keyFor = ""
      message.setText("The key stays in the protected store of your system and goes only to this address.")
      tellShared()
    def list(others: Vector[String]) = s"${others.mkString(", ")} ${if others.size == 1 then "uses" else "use"}"
    def tellShared(): Unit = shared.setText(sharing(address) match
      case Vector() => ""
      case others => s"${list(others)} the same address and so the same key. A new key here is a new key there.")
    names.getItems.setAll((fresh +: load().map(_.name))*)
    names.setValue(chosen.fold(fresh)(_.name))
    names.valueProperty().addListener((_, left, _) =>
      if left != null then drafts(left) = (name.getText, base.getText, model.getEditor.getText)
      show(current)
      drafts.get(names.getValue).foreach { (title, url, wanted) =>
        name.setText(title)
        base.setText(url)
        model.setValue(wanted)
        model.getEditor.setText(wanted)
      })
    show(chosen)
    base.textProperty().addListener((_, _, _) => tellShared())
    Vector(name.textProperty(), base.textProperty(), key.textProperty(), model.getEditor.textProperty(), names.valueProperty()).foreach(_.addListener((_, _, _) => turn += 1))
    // More letters do not make it a key for another server: only an empty field takes a new one.
    key.textProperty().addListener((_, before, now) => if now.isEmpty then keyFor = "" else if before.isEmpty then keyFor = address)
    place.setOnAction(_ => Ai.known.find(_._1 == place.getValue).foreach { (title, url) =>
      if name.getText.isBlank || Ai.known.exists(_._1 == name.getText) then name.setText(title)
      base.setText(url)
      model.getItems.clear()
      ownKey()
    })

    /** Shows the answer only while the fields are as they were when the question was asked. */
    def asked[A](work: A => Unit): A => Unit =
      val then0 = turn
      result => if then0 == turn && window.isShowing then work(result) else if window.isShowing then message.setText("The settings were changed meanwhile. Try again.")
    /** The key for this address, and what to add when the server refuses: a store that did not answer may have one. Many
      * servers need none, and some systems have no store, so that alone is no reason to ask nobody.
      */
    def usable(work: (Option[String], String) => Unit): Unit = if ownKey() then
      val typed = key.getText.trim
      if typed.nonEmpty && !Secrets.valid(typed) then message.setText("This key has characters that no key has. Copy it again.")
      else
        val url = address
        message.setText("Connecting…")
        InBackground {
          val found = usedKey(url, typed)
          (found, found.isEmpty && !secrets.gone(url))
        }(asked {
          case scala.util.Success((_, true)) => work(None, "\n" + Secrets.closed)
          case found => work(found.toOption.flatMap(_._1), "")
        })
    val find = button("Load models") {
      val url = address
      usable((secret, note) => InBackground(LocalAI.remoteModels(url, secret))(asked { found =>
        found.toEither match
          case Left(error) => message.setText(plain(error) + note)
          case Right(models) =>
            val before = model.getEditor.getText
            model.getItems.setAll(models*)
            val now = models.find(_ == before).orElse(if before.isBlank then models.headOption else None).getOrElse(before)
            model.setValue(now)
            model.getEditor.setText(now)
            message.setText(if models.isEmpty then "Connected, but the server has no models" else s"Connected. ${models.size} model${if models.size == 1 then "" else "s"}, choose one.")
      }))
    }
    val test: Button = button("Test")(())
    test.setOnAction(_ => Ai.checked(if name.getText.isBlank then "Test" else name.getText, address, model.getEditor.getText, Vector.empty) match
      case Left(reason) => message.setText(reason)
      case Right(server) => usable { (secret, note) =>
        test.setDisable(true)
        message.setText("Waiting for an answer…")
        val started = LocalAI.remotePrompt(server.base, server.model, "Answer with one word: ready", () => secret, 60000)
        testing = Some(started)
        started.result.whenComplete {
          val told = asked[Either[Throwable, forge.CliResult]] {
            case Left(error) => message.setText(plain(error) + note)
            case Right(result) => message.setText(s"${server.name} works. The answer: " + result.stdout.trim.take(80))
          }
          (result, error) => Platform.runLater { () =>
            test.setDisable(false)
            told(if error != null then Left(error) else Right(result))
          }
        }
      })
    def stayed(url: String): Unit = ui.error("The key may still be there", s"The protected store of your system did not confirm that the key for $url is gone. Look for it there: its name is “aivrelon Plugin Studio”.", owner)
    /** The window can be used again; what was not saved is said in it. */
    def settled[A](work: A => Unit): scala.util.Try[A] => Unit = done =>
      committing = false
      window.getScene.getRoot.setDisable(false)
      done.fold(error => message.setText("This was not saved: " + InBackground.message(error)), work)
    val add = button("Save and use", "primary-button")(if ownKey() then
      val before = begun
      // Those who were told to get the new key too.
      val told = sharing(address).toSet
      val others = load().filterNot(one => before.exists(_.name == one.name))
      val typed = key.getText.trim
      if typed.nonEmpty && !Secrets.valid(typed) then message.setText("This key has characters that no key has. Copy it again.")
      else Ai.checked(name.getText, address, model.getEditor.getText, others) match
        case Left(reason) => message.setText(reason)
        case Right(server) if typed.nonEmpty && sharing(server.base).nonEmpty && !ui.confirm("Replace the shared key?",
            s"${list(sharing(server.base))} this address too, so the new key replaces the one there.", "Replace", window, danger = true) => ()
        case Right(server) =>
          // From here on it is being saved: nothing can be changed or cancelled until it is done.
          committing = true
          turn += 1
          window.getScene.getRoot.setDisable(true)
          InBackground(registry.change { all =>
            // Another Studio may have changed the list since this window was opened.
            val others = all.filterNot(one => before.exists(_.name == one.name))
            val now = before.flatMap(old => all.find(_.name == old.name))
            val users = others.filter(_.base == server.base).map(_.name)
            if others.exists(_.name.equalsIgnoreCase(server.name)) then (all, Left((now, s"Another Plugin Studio has just added an AI called ${server.name}. Choose another name.")))
            else if now != before then (all, Left((now, now.fold(s"Another Plugin Studio has removed ${before.get.name} meanwhile. Your values are still here: save again to add it.")(newer =>
              s"Another Plugin Studio has changed ${newer.name} meanwhile. It uses ${newer.base} and the model ${newer.model} now. Your values are still here: save again to put them in place of those."))))
            else if typed.nonEmpty && users.exists(!told(_)) then (all, Left((now, s"${list(users)} this address too since a moment ago. Save again if the new key is for all of them.")))
            else
              val kept = typed.isEmpty || secrets.write(server.base, typed)
              val left = before.map(_.base).filter(old => old != server.base && !others.exists(_.base == old))
              left.foreach(secrets.forget)
              (others :+ server, Right((kept, left.filterNot(secrets.gone))))
          })(settled {
            case Left((now, reason)) =>
              begun = now
              message.setText(reason)
              tellShared()
            case Right((kept, left)) =>
              changed(Some(server))
              window.close()
              if !kept then
                ui.error("The key was not saved", "This system has no protected store that Studio can use. The key works until you close Studio.", owner)
              left.foreach(stayed)
          })
    )
    val remove = button("Remove")(current.foreach { server =>
      val others = sharing(server.base)
      if ui.confirm(s"Remove ${server.name}?", if others.isEmpty then "Its address and its key are removed from this computer."
          else s"Its address is removed from this computer. The key stays, because ${others.mkString(", ")} ${if others.size == 1 then "uses" else "use"} the same address.", "Remove", window, danger = true) then
        // The window stays until the key is gone: the same address, added again at once, must not lose its new key.
        committing = true
        turn += 1
        window.getScene.getRoot.setDisable(true)
        InBackground(registry.change { all =>
          if !all.contains(server) then throw IllegalStateException(s"another Plugin Studio has changed ${server.name} meanwhile. Open this window again.")
          val rest = all.filterNot(_ == server)
          // The key goes with the last one that uses it, also when another Studio has just added one.
          val needed = rest.exists(_.base == server.base)
          if !needed then secrets.forget(server.base)
          (rest, needed || secrets.gone(server.base))
        })(settled { gone =>
          changed(None)
          window.close()
          if !gone then stayed(server.base)
        })
    })
    remove.disableProperty().bind(names.valueProperty().isEqualTo(fresh))
    val address1 = row(base, place)
    javafx.scene.layout.HBox.setHgrow(base, Priority.ALWAYS)
    val models = row(model, find)
    javafx.scene.layout.HBox.setHgrow(model, Priority.ALWAYS)
    val form = VBox(12, label("Any server that speaks the usual OpenAI protocol: a model on this computer or a service on the internet.", "muted small wrap"),
      field("AI", names), field("Name", name), field("Address", address1), field("Key", key), shared, field("Model", models), message)
    // Long names and answers scroll, and the buttons are always there.
    val scroll = ScrollPane(form)
    scroll.setFitToWidth(true)
    scroll.setMinHeight(80)
    VBox.setVgrow(scroll, Priority.ALWAYS)
    form.setPadding(Insets(0, 10, 0, 0))
    val actions = row(remove, space(), test, button("Cancel")(window.close()), add)
    actions.setMinHeight(Region.USE_PREF_SIZE)
    val content = VBox(12, label("Your own AI", "window-title"), scroll, actions)
    content.setPadding(Insets(4, 0, 0, 0))
    window = ui.window("Your own AI", content, 560, 540, over)
    window.setOnHidden(_ => testing.foreach(_.cancel()))
    window.setOnCloseRequest(event => if committing then event.consume())
    window.getScene.addEventFilter(javafx.scene.input.KeyEvent.KEY_PRESSED, event => if committing then event.consume())
    window.show()

  private def plain(error: Throwable): String = Option(InBackground.message(error)).getOrElse("The server did not answer.").stripPrefix("requirement failed: ")
