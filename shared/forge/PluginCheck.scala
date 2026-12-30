package forge

import com.google.gson.{JsonObject, JsonPrimitive}
import java.nio.file.{Files, Path}
import java.util.concurrent.CompletableFuture
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.util.Try

/** Tries a plugin without the window: checks plugin.json, then starts the script against a sample file and presses
  * everything once. Nothing in the editor changes, no program from an action is started and no AI is asked.
  */
object PluginCheck:
  case class Report(ok: Boolean, lines: Vector[String]):
    override def toString: String = lines.mkString("\n")

  /** Ends the check that it was given to, with every program of it, also when the check has not started yet. */
  final class Stop:
    private var ended = false
    private var trial = Option.empty[() => Unit]
    def apply(): Unit =
      val work = synchronized {
        ended = true
        trial
      }
      work.foreach(_())
    def done: Boolean = synchronized(ended)
    private[PluginCheck] def during(end: () => Unit): Boolean = synchronized {
      trial = Some(end)
      !ended
    }

  /** The program that the check of this folder starts, with every argument; None when it only reads or compiles. Left:
    * the program is not here, so nothing starts.
    */
  def starts(
    folder: Path,
    manifest: PluginManifest,
    locate: String => Option[String] = PlatformTools.locate
  ): Option[Either[String, Vector[String]]] =
    Option.when(manifest.level == PluginLevel.Script)(
      PluginScript.command(manifest, folder.toAbsolutePath.normalize, locate)
    )

  /** `agreed` is the command that the user saw: any other one is not started. Without it the user started the check
    * directly and knows what is in the folder.
    */
  def apply(
    folder: Path,
    answer: FiniteDuration = 10.seconds,
    locate: String => Option[String] = PlatformTools.locate,
    agreed: Option[Vector[String]] = None,
    stop: Stop = Stop()
  ): Report =
    PluginManifest.read(folder.toAbsolutePath.normalize) match
      case Left(problems)  => Report(false, "plugin.json has mistakes:" +: problems.map("  " + _))
      case Right(manifest) =>
        val head = Vector(s"plugin.json is fine: ${manifest.name} ${manifest.version}, ${manifest.details}") ++
          Option.when(manifest.commands.exists(_.shortcut.nonEmpty))(
            "NOTE: whether a keyboard shortcut is still free shows only in aivrelon: it leaves out one that is taken."
          )
        manifest.level match
          case PluginLevel.Simple     => Report(true, head :+ "OK")
          case PluginLevel.FullAccess =>
            val result = module(folder.toAbsolutePath.normalize, manifest)
            Report(
              result.isRight,
              head ++
                result.fold(problems => "The plugin does not work yet:" +: problems.map("  PROBLEM: " + _), identity)
            )
          case PluginLevel.Script =>
            // Looked for once: what was compared is what starts.
            val places = mutable.HashMap.empty[String, Option[String]]
            val once = (name: String) => places.synchronized(places.getOrElseUpdate(name, locate(name)))
            val command = starts(folder, manifest, once).flatMap(_.toOption)
            if agreed.exists(wanted => command.exists(_ != wanted)) then
              Report(false, head :+ "Nothing was started: plugin.json names another program now. Press Check again.")
            else
              val result = Trial(folder.toAbsolutePath.normalize, manifest, answer, once, stop).run()
              Report(result.ok, head ++ result.lines)

  /** The part of the check that runs nothing of the plugin: plugin.json and the API it is made for. A package from the
    * catalog passes it before the user is asked, and scripts/catalog.sh before an example is published.
    */
  def manifest(folder: Path): Report =
    PluginManifest.read(folder.toAbsolutePath.normalize) match
      case Left(problems)  => Report(false, "plugin.json has mistakes:" +: problems.map("  " + _))
      case Right(manifest) =>
        Report(
          true,
          Vector(s"plugin.json is fine: ${manifest.name} ${manifest.version}, ${manifest.details}")
        )

  /** Builds the sources aside and looks at the class without running it: it needs the real window. */
  private def module(dir: Path, manifest: PluginManifest): Either[Vector[PluginProblem], Vector[String]] =
    val built = PluginBuild.sources(dir).nonEmpty
    val temp = Files.createTempFile("aivrelon-check-", ".jar")
    try
      val jar = if built then temp else dir.resolve(manifest.jar.get)
      (if built then PluginBuild.build(dir, jar) else Right(())).flatMap { _ =>
        scala.util.Using.resource(PluginLoader(manifest.id, jar))(PluginLoader.entry(
          _,
          manifest.entryClass.get
        )).left.map(reason => Vector(PluginProblem("class", reason)))
      }.map(_ =>
        Vector(
          if built then "The sources compile." else "The jar was found.",
          s"${manifest.entryClass.get} is a plugin."
        ) ++ Option.when(!manifest.background)(
          "NOTE: it runs on the thread of the window, which waits for every call. Add \"thread\": \"background\" to plugin.json, and use context.ui(...) for your own parts of the window (API 1.6)."
        ) ++ Vector(
          "What it does shows only in aivrelon: install it or press Try in Plugin Studio.",
          "OK"
        )
      )
    finally Files.deleteIfExists(temp)

  /** `--check-plugin <folder> [report file]`; the file helps on Windows, where a windowed program has no console. */
  def main(args: Seq[String]): Int = args match
    case Seq(folder, rest*) if rest.size <= 1 =>
      val report = Try(apply(Path.of(folder))).recover(error => Report(false, Vector(InBackground.message(error)))).get
      System.out.write((report.toString + "\n").getBytes("UTF-8"))
      System.out.flush()
      rest.foreach(file => Files.writeString(Path.of(file), report.toString + "\n"))
      if report.ok then 0 else 1
    case _ =>
      System.out.println("Usage: --check-plugin <plugin folder> [report file]")
      2

  private final class Trial(
    dir: Path,
    manifest: PluginManifest,
    answer: FiniteDuration,
    locate: String => Option[String],
    stop: Stop
  ) extends PluginHost:
    private val ui = Threads.single("plugin-check")
    private val lines = mutable.ArrayBuffer.empty[String]
    private val used = mutable.Set.empty[PluginPermission]
    @volatile private var broken = false
    private val sample = "# TODO: greet everyone   \n\n\n\ndef hello(name):\n    print(\"Hello, \" + name)\n"
    private val scripts =
      PluginScripts(this, work => ui.execute(work), answer, locate, PluginScript.ordinary, watched = true)
    private def on[A](work: => A): A = ui.submit[A](() => work).get()
    private def say(line: String): Unit = lines += "  " + line.linesIterator.mkString("\n    ")
    private def problem(line: String): Unit =
      broken = true
      say("PROBLEM: " + line)

    private def end(): Unit =
      broken = true
      Problems.ignore("The check has ended by itself")(on(scripts.close()))

    def run(): Report =
      try
        if !stop.during(() => end()) then broken = true
        on {
          lines += "start"
          if !broken then scripts.sync(Vector(InstalledPlugin(manifest.id, dir, Some(manifest), PluginState.On)), true)
        }
        settle()
        manifest.commands.filter(_.action == PluginAction.Script).foreach(command =>
          step("command " + command.id)(scripts.command(manifest.id, command.id))
        )
        PluginFormat.passive.filter(manifest.events).foreach(event => step("event " + event)(scripts.notify(event)))
        on(scripts.panel(manifest.id)).foreach { panel =>
          val values = JsonObject()
          val controls = panel.items.flatMap {
            case PanelItem.Button(id, _, _)     => Some(id -> None)
            case PanelItem.Field(id, _, value)  => values.addProperty(id, value); Some(id -> Some(JsonPrimitive(value)))
            case PanelItem.Switch(id, _, state) => values.addProperty(id, state); Some(id -> Some(JsonPrimitive(state)))
            case PanelItem.Slider(id, _, _, _, value) =>
              val number: Number = if value == value.round then value.round else value
              values.addProperty(id, number)
              Some(id -> Some(JsonPrimitive(number)))
            case PanelItem.Rows(id, rows) =>
              if rows.size > 1 then
                lines += s"Note: only the first of the ${rows.size} rows of \"$id\" is chosen in this check."
              rows.headOption.map((row, _) => id -> Some(JsonPrimitive(row)))
            case _ => None
          }
          controls.foreach((id, value) =>
            step("panel " + id)(scripts.panelUsed(manifest.id, id, value, values))
          )
        }
        on {
          // files.read also puts the text into events, and nobody can see from outside whether the script looks at it.
          val spare = (manifest.permissions - PluginPermission.ReadFiles).diff(used.toSet).toVector.sortBy(_.ordinal)
          if !broken && spare.nonEmpty then
            lines +=
              "Note: not used in this check, remove if the plugin does not need it: " + spare.map(_.key).mkString(", ")
          lines +=
            (if stop.done then "The check was stopped." else if broken then "The plugin does not work yet." else "OK")
          Report(!broken, lines.toVector)
        }
      finally
        on(scripts.close())
        ui.shutdown()

    private def step(name: String)(work: => Any): Unit = if !broken then
      on { lines += name; work }
      settle()

    /** Until the script has finished every event, the answers to its own requests included. */
    private def settle(): Unit =
      // A script that hangs is stopped by the scripts themselves; the limit is only the last guard.
      if !Waiting.until(10.minutes, 15, broken)(on(scripts.idle(manifest.id))) && !broken then
        problem("It did not finish in ten minutes.")

    def editor: EditorState = EditorState(Some("sample.py"), "Python", 1, sample, "print(\"Hello, \" + name)", 6, None)
    def message(plugin: PluginManifest, text: String): Unit = say("message: " + text)
    def log(plugin: PluginManifest, line: String): Unit = say("log: " + line)
    def refused(plugin: PluginManifest, reason: String, answered: Boolean): Unit =
      if !answered then problem(reason) else say("refused: " + reason)
    def files: Vector[String] = { used += PluginPermission.ReadFiles; Vector("sample.py") }
    def read(file: String): Either[String, String] =
      used += PluginPermission.ReadFiles
      if file == "sample.py" then Right(sample) else Left(s"The project has no file \"$file\".")
    def replaceText(plugin: PluginManifest, text: String): Either[String, Unit] =
      edited(s"edit: whole file, ${text.linesIterator.size} lines")
    def replaceSelection(plugin: PluginManifest, text: String): Either[String, Unit] =
      edited("edit: selection becomes " + text.take(200))
    private def edited(line: String): Either[String, Unit] =
      used += PluginPermission.WriteFiles
      say(line)
      Right(())
    def open(file: String, line: Option[Int]): Either[String, Unit] =
      used += PluginPermission.ReadFiles
      say("open: " + file + line.fold("")(":" + _))
      if file == "sample.py" then Right(()) else Left(s"The project has no file \"$file\".")
    def run(plugin: PluginManifest, command: Vector[String]): Either[String, Unit] =
      used += PluginPermission.Run
      say("run (not started in this check): " + command.mkString(" "))
      Right(())
    def aiReadsCode: Boolean = true
    def ask(plugin: PluginManifest, text: String)(done: Either[String, String] => Unit): Either[String, AiRequest] =
      used += PluginPermission.Ai
      say("ask (answered with a sample in this check): " + text.take(300))
      ui.execute(() => done(Right("Sample answer")))
      Right(new AiRequest:
        def result = CompletableFuture[CliResult]()
        def cancel() = ())
    def panelChanged(plugin: PluginManifest, show: Boolean): Unit =
      scripts.panel(plugin.id).foreach(panel => say(s"panel: ${panel.title}, ${panel.items.size} items"))
    def restarted(plugin: PluginManifest, reason: String): Unit = problem(reason)
    def gaveUp(plugin: PluginManifest, reason: String): Unit = if !broken then problem(reason)
