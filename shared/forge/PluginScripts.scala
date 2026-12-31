package forge

import com.google.gson.{JsonArray, JsonElement, JsonObject, JsonPrimitive}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.concurrent.duration.*
import scala.util.Try

/** What the editor shows right now. */
case class EditorState(
  file: Option[String],
  language: String,
  version: Int,
  text: String,
  selection: String,
  line: Int,
  project: Option[Path],
  column: Int = 1
)

/** What scripts can reach in the window. Everything is called on the interface thread; Left explains a refusal. */
trait PluginHost:
  def editor: EditorState
  def message(plugin: PluginManifest, text: String): Unit
  def log(plugin: PluginManifest, line: String): Unit
  def files: Vector[String]
  def read(file: String): Either[String, String]
  def replaceText(plugin: PluginManifest, text: String): Either[String, Unit]
  def replaceSelection(plugin: PluginManifest, text: String): Either[String, Unit]
  def open(file: String, line: Option[Int]): Either[String, Unit]
  def run(plugin: PluginManifest, command: Vector[String]): Either[String, Unit]

  /** Whether the user lets the AI see code. */
  def aiReadsCode: Boolean
  def ask(plugin: PluginManifest, text: String)(done: Either[String, String] => Unit): Either[String, AiRequest]
  def panelChanged(plugin: PluginManifest, show: Boolean): Unit

  /** An action was refused. `answered` means that the script was told and may deal with it. */
  def refused(plugin: PluginManifest, reason: String, answered: Boolean): Unit

  /** The script failed for the first time and starts again. */
  def restarted(plugin: PluginManifest, reason: String): Unit

  /** The script failed twice and stays off. */
  def gaveUp(plugin: PluginManifest, reason: String): Unit

  /** The script does not start now, although the plugin stays switched on. */
  def blocked(plugin: PluginManifest, reason: String): Unit = ()

/** Starts and stops the scripts of switched-on plugins, tells them what happens and does what they ask within their
  * permissions.
  */
final class PluginScripts(
  host: PluginHost,
  onUi: Runnable => Unit,
  answer: FiniteDuration = 10.seconds,
  locate: String => Option[String] = PlatformTools.locate,
  /** Which variables of the environment a script gets, by name. */
  keeps: String => Boolean = _ => true,
  /** For a check: every program that a script starts ends with it, see `PluginScript`, and a script that failed is not
    * started again. It may have done something already, and nobody asked for that twice.
    */
  watched: Boolean = false,
  /** Why a plugin must not start at this moment. Asked before every start, also a repeated or a late one. */
  barred: PluginManifest => Option[String] = _ => None
):
  import PluginScripts.*
  private final class Running(val plugin: PluginManifest, val dir: Path, val stamp: String):
    var script: PluginScript = null
    var panel = Option.empty[PluginPanel]
    var requests = Vector.empty[AiRequest]
    var asks = 0
    var used = 0L
  @volatile private var running = Map.empty[String, Running]

  /** Told to stop and perhaps still there: the next one starts only when they are gone, both write the same files. */
  private var ending = Map.empty[String, Vector[PluginScript]]
  private var waiting = Map.empty[String, () => Unit]
  private var failures = Map.empty[String, Long]
  private var reasons = Map.empty[String, String]

  def trouble(id: String): Option[String] = reasons.get(id)
  def panel(id: String): Option[PluginPanel] = running.get(id).flatMap(_.panel)
  def panels: Vector[(PluginManifest, Path, PluginPanel)] =
    running.values.toVector.sortBy(_.plugin.name.toLowerCase).flatMap(r => r.panel.map((r.plugin, r.dir, _)))
  def isRunning(id: String): Boolean = running.contains(id)

  /** The script finished every event and waits for no AI answer. */
  def idle(id: String): Boolean = running.get(id).exists(item => item.requests.isEmpty && item.script.idle)
  def wants(event: String): Boolean = running.values.exists(_.plugin.events(event))

  /** Makes the running scripts match the installed plugins. */
  def sync(plugins: Vector[InstalledPlugin], enabled: Boolean): Unit =
    val wanted = plugins.collect {
      case InstalledPlugin(_, dir, Some(manifest), PluginState.On, _)
          if enabled && manifest.level == PluginLevel.Script =>
        (manifest, dir, stamp(manifest, dir))
    }
    waiting = Map.empty
    running.values.filterNot(r => wanted.contains((r.plugin, r.dir, r.stamp))).toVector.foreach(r => stop(r.plugin.id))
    wanted.filterNot((manifest, _, _) => running.contains(manifest.id)).foreach { (manifest, dir, stamp) =>
      failures -= manifest.id
      // Why it waits is still true then.
      if ending.contains(manifest.id) then waiting += manifest.id -> (() => launch(manifest, dir, stamp))
      else launch(manifest, dir, stamp)
    }

  /** Different after every installation, whatever times the files have. */
  private def stamp(manifest: PluginManifest, dir: Path): String =
    PluginFiles.read(dir).fold("")(_.generation) + " " +
      manifest.main.flatMap(main => Try(Files.getLastModifiedTime(dir.resolve(main)).toString).toOption).getOrElse("")

  private def launch(manifest: PluginManifest, dir: Path, stamp: String): Unit =
    reasons -= manifest.id
    barred(manifest).fold(begin(manifest, dir, stamp))(block(manifest, _))
  private def block(plugin: PluginManifest, reason: String): Unit =
    reasons += plugin.id -> reason
    host.blocked(plugin, reason)
  private def begin(manifest: PluginManifest, dir: Path, stamp: String): Unit =
    PluginScript.command(manifest, dir, locate) match
      case Left(reason)   => giveUp(manifest, reason)
      case Right(command) =>
        val item = Running(manifest, dir, stamp)
        def current: Boolean = running.get(manifest.id).exists(_ eq item)
        item.script = PluginScript(
          command,
          dir,
          answer,
          message =>
            val finished = CountDownLatch(1)
            onUi(() =>
              try if current then perform(item, message)
              finally finished.countDown()
            )
            // Ends the wait when the app is closing and the interface no longer answers.
            while !finished.await(1, TimeUnit.SECONDS) && current do ()
          ,
          reason => onUi(() => if current then failed(item, reason)),
          line => onUi(() => if current then host.log(manifest, line)),
          keeps,
          watched
        )
        running += manifest.id -> item
        item.script.send(event(item, "start"))
        item.script.start()

  private def failed(item: Running, reason: String): Unit =
    val id = item.plugin.id
    drop(id)
    val now = System.nanoTime()
    val again = failures.get(id).exists(last => now - last < 10.minutes.toNanos)
    failures += id -> now
    if again || watched then giveUp(item.plugin, reason)
    else
      host.restarted(item.plugin, reason)
      launch(item.plugin, item.dir, item.stamp)

  private def giveUp(plugin: PluginManifest, reason: String): Unit =
    reasons += plugin.id -> reason
    host.gaveUp(plugin, reason)

  private def drop(id: String): Option[Running] =
    val found = running.get(id)
    running -= id
    found.foreach { item =>
      item.requests.foreach(_.cancel())
      if item.panel.nonEmpty then host.panelChanged(item.plugin, false)
    }
    found

  def stop(id: String): Unit =
    waiting -= id
    drop(id).foreach { item =>
      val script = item.script
      ending += id -> (ending.getOrElse(id, Vector.empty) :+ script)
      script.stop(
        () =>
          onUi(() =>
            val left = ending.getOrElse(id, Vector.empty).filterNot(_ eq script)
            if left.nonEmpty then ending += id -> left
            else
              ending -= id
              waiting.get(id).foreach { start =>
                waiting -= id
                if !running.contains(id) then start()
              }
          ),
        () =>
          onUi(() =>
            block(
              item.plugin,
              "A program that it started before does not end. The plugin starts again when that program is gone; closing aivrelon helps too."
            )
          )
      )
    }

  /** Returns the scripts to wait for with `stopNow`, away from the interface thread. They stay known until they are
    * really gone, so nothing starts beside one that does not end.
    */
  def release(id: String): Vector[PluginScript] =
    stop(id)
    ending.getOrElse(id, Vector.empty)
  def close(): Unit =
    val scripts = running.values.toVector
    running = Map.empty
    waiting = Map.empty
    scripts.foreach(_.requests.foreach(_.cancel()))
    PluginScript.stopNow(scripts.map(_.script) ++ ending.values.flatten)
    ()

  // What scripts are told

  /** Passive events reach only the plugins that asked for them in plugin.json. */
  def notify(kind: String, except: Option[String] = None): Unit =
    running.values.filter(item => item.plugin.events(kind) && !except.contains(item.plugin.id)).foreach { item =>
      if kind == "saved" then item.asks = asksPerAction
      item.script.send(event(item, kind), replace = true)
    }

  def command(plugin: String, id: String): Boolean = byUser(plugin, "command")(_.addProperty("command", id))

  def panelUsed(plugin: String, control: String, value: Option[JsonPrimitive], values: JsonObject): Boolean =
    byUser(plugin, "panel") { event =>
      event.addProperty("control", control)
      value.foreach(event.add("value", _))
      event.add("values", values)
    }

  private def byUser(plugin: String, kind: String)(fill: JsonObject => Unit): Boolean =
    running.get(plugin).foreach { item =>
      item.asks = asksPerAction
      item.used = System.nanoTime()
      val message = event(item, kind)
      fill(message)
      item.script.send(message)
    }
    running.contains(plugin)

  /** The state of the editor comes with every event, so simple scripts never have to ask for it. */
  private def event(item: Running, kind: String): JsonObject =
    val state = host.editor
    val json = JsonObject()
    json.addProperty("event", kind)
    json.addProperty("api", PluginManifest.api)
    state.file.foreach(json.addProperty("file", _))
    json.addProperty("language", state.language)
    json.addProperty("version", state.version)
    if item.plugin.permissions(PluginPermission.ReadFiles) then
      json.addProperty("text", state.text)
      json.addProperty("selection", state.selection)
      json.addProperty("line", state.line)
      json.addProperty("column", state.column)
      state.project.foreach(root => json.addProperty("project", root.toString))
    json

  // What scripts ask for

  private def perform(item: Running, message: JsonObject): Unit =
    val id = Option(message.get("id")).filter(_.isJsonPrimitive)
    val problems = scala.collection.mutable.ArrayBuffer.empty[PluginProblem]
    val reader = PluginManifest.Reader(message, "", problems)
    def reply(result: Either[String, JsonElement]): Unit =
      id.foreach { value =>
        val json = event(item, "answer")
        json.add("id", value)
        json.addProperty("ok", result.isRight)
        result.fold(json.addProperty("error", _), json.add("value", _))
        item.script.send(json)
      }
      result.left.foreach { reason =>
        host.refused(item.plugin, reason, id.nonEmpty)
      }
    def allowed(permission: PluginPermission)(work: => Either[String, JsonElement]): Either[String, JsonElement] =
      if item.plugin.permissions(permission) then checked(work)
      else Left(s"Add \"${permission.key}\" to \"permissions\" in plugin.json to do this.")
    def checked(work: => Either[String, JsonElement]): Either[String, JsonElement] =
      if problems.nonEmpty then Left(problems.mkString("\n")) else work
    def nothing(result: Either[String, Unit]): Either[String, JsonElement] = result.map(_ => JsonPrimitive(true))
    val action = reader.text("do")
    // A panel names the mistakes inside its items by itself.
    if action != "panel" then
      PluginFormat.actions.map(_._1).find(_.name == action).foreach(shape => reader.only(shape.keys))
    action match
      case "message" =>
        val text = reader.text("text", 300)
        reply(checked { host.message(item.plugin, text); nothing(Right(())) })
      case "panel" =>
        reply(PluginPanel.parse(message).left.map(_.mkString("\n")).map { panel =>
          item.panel = Option.when(panel.items.nonEmpty)(panel)
          // A panel may come forward only as an answer to the user, never in the middle of typing.
          host.panelChanged(
            item.plugin,
            reader.flag("show") && item.panel.nonEmpty && System.nanoTime() - item.used < 10.seconds.toNanos
          )
          JsonPrimitive(true)
        })
      case "files" => reply(allowed(PluginPermission.ReadFiles) {
          val list = JsonArray()
          host.files.foreach(list.add)
          Right(list)
        })
      case "read" =>
        val file = reader.text("file")
        reply(allowed(PluginPermission.ReadFiles)(host.read(file).map(JsonPrimitive(_))))
      case "open" =>
        val file = reader.text("file")
        val line = Option.when(reader.has("line"))(reader.decimal("line", 1).toInt)
        reply(allowed(PluginPermission.ReadFiles)(nothing(host.open(file, line))))
      case "edit" =>
        val whole = reader.has("text")
        if whole == reader.has("selection") then
          reader.fail("", "Give either \"text\" for the whole file or \"selection\" for the selected part.")
        val text = reader.plain(if whole then "text" else "selection", 1024 * 1024)
        if whole && !reader.has("version") then
          reader.fail("version", "Send back the \"version\" from the event that this text was made from.")
        val state = host.editor
        reply(allowed(PluginPermission.WriteFiles) {
          if state.file.isEmpty then Left("Open a file first.")
          else if reader.optional("file").exists(!state.file.contains(_)) then Left("Another file is open now.")
          else if whole && reader.decimal("version", -1) != state.version then
            Left("The text changed in the meantime, so the edit was skipped.")
          else nothing(if whole then host.replaceText(item.plugin, text) else host.replaceSelection(item.plugin, text))
        })
      case "run" =>
        val command = reader.texts("command")
        if command.isEmpty || command.head.isBlank then
          reader.fail("command", "List the program and its arguments, for example [\"npm\", \"test\"].")
        reply(allowed(PluginPermission.Run)(nothing(host.run(item.plugin, command))))
      case "ask" =>
        val text = reader.text("text", 200000)
        if id.isEmpty then reader.fail("id", "Give an id, the answer comes back with it.")
        val started = allowed(PluginPermission.Ai) {
          if item.plugin.permissions(PluginPermission.ReadFiles) && !host.aiReadsCode then
            Left("The AI may not see code. Allow code access in AI Access first.")
          else if item.requests.nonEmpty then Left("Wait for the previous AI answer.")
          else if item.asks <= 0 then
            Left("A plugin can ask the AI only after the user does something, up to five times.")
          else
            item.asks -= 1
            host.ask(item.plugin, text) { result =>
              item.requests = Vector.empty
              if running.get(item.plugin.id).exists(_ eq item) then reply(result.map(JsonPrimitive(_)))
            }.map { request =>
              item.requests = Vector(request)
              JsonPrimitive(true)
            }
        }
        // The answer itself is sent when it arrives.
        started.left.foreach(reason => reply(Left(reason)))
      case found =>
        if found.nonEmpty then reader.oneOf("do", found, actions)
        reply(Left(problems.mkString("\n")))

object PluginScripts:
  val actions: Vector[String] = PluginFormat.actions.map(_._1.name)
  private val asksPerAction = 5
