package forge

import com.google.gson.{JsonObject, JsonParser}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.concurrent.{ScheduledFuture, TimeUnit}
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.control.NonFatal

/** One running script. It receives one event at a time as a line of JSON and prints actions as lines of JSON. The next
  * event is sent after the script prints {"do":"done"}, so a slow script never gets a growing pile of work.
  *
  * `act` runs on a background thread and returns when the action is finished. `failed` is called once at most.
  */
final class PluginScript(
  command: Vector[String],
  dir: Path,
  answer: FiniteDuration,
  act: JsonObject => Unit,
  failed: String => Unit,
  log: String => Unit,
  /** Which variables of the environment the script gets, by name. */
  keeps: String => Boolean = _ => true,
  /** Remembers every program that the script starts, so that none is left when the script has ended. For checks:
    * looking at all programs of the computer again and again is too much for a script that runs all day.
    */
  watched: Boolean = false
):
  import PluginScript.*
  private val queue = mutable.ArrayDeque.empty[JsonObject]
  private val tail = mutable.ArrayDeque.empty[String]
  private var child = Option.empty[Process]
  private var current = Option.empty[JsonObject]
  private var deadline = Option.empty[ScheduledFuture[?]]
  private var closed = false
  private val family = java.util.concurrent.ConcurrentHashMap.newKeySet[ProcessHandle]()
  @volatile private var handling = false

  /** Held while the program is being started: whoever stops the script then finds the program or prevents it. */
  private val starting = Object()

  def start(): Unit = background(run())

  /** `replace` drops an older waiting event of the same kind: only the newest state matters. */
  def send(event: JsonObject, replace: Boolean = false): Unit =
    val full = synchronized {
      if closed then false
      else
        if replace then queue.filterInPlace(_.get("event") != event.get("event"))
        queue += event
        next()
        queue.size > maxWaiting
    }
    if full then fail("It does not keep up with events.")

  /** Every event so far is finished. */
  def idle: Boolean = synchronized(child.nonEmpty && current.isEmpty && queue.isEmpty)

  private def next(): Unit = synchronized {
    if !closed && current.isEmpty && queue.nonEmpty then
      child.foreach { process =>
        val event = queue.removeHead()
        current = Some(event)
        watch(event, answer)
        background(Try {
          val out = process.getOutputStream
          out.write((event.toString + "\n").getBytes(UTF_8))
          out.flush()
        })
      }
  }

  private def watch(event: JsonObject, time: FiniteDuration): Unit =
    deadline = Some(timer.schedule((() => expired(event)): Runnable, time.toMillis, TimeUnit.MILLISECONDS))

  private def expired(event: JsonObject): Unit =
    val late = synchronized {
      if closed || !current.exists(_ eq event) then false
      // The script is waiting for aivrelon, not the other way round.
      else if handling then
        watch(event, 1.second)
        false
      else true
    }
    if late then
      fail(
        s"It did not finish the event \"${event.get("event").getAsString}\" in ${answer.toSeconds} seconds. A script prints {\"do\":\"done\"} after every event."
      )

  private def run(): Unit =
    try
      val builder = Processes.builder(command*).directory(dir.toFile)
      val environment = builder.environment()
      environment.keySet.removeIf(name => !keeps(name))
      PlatformTools.putPath(environment, PlatformTools.search.mkString(java.io.File.pathSeparator))
      Seq("PYTHONUTF8", "PYTHONUNBUFFERED", "PYTHONDONTWRITEBYTECODE").foreach(environment.put(_, "1"))
      val process = starting.synchronized {
        if synchronized(closed) then throw IllegalStateException("It was stopped before it started.")
        val started = builder.start()
        if watched then watchFamily(started)
        synchronized {
          child = Some(started)
          next()
        }
        started
      }
      val errors = background(lines(process.getErrorStream)(note))
      var second = 0L
      var count = 0
      lines(process.getInputStream) { line =>
        val now = System.nanoTime() / 1000000000L
        if now != second then
          second = now
          count = 0
        count += 1
        if count > maxPerSecond then fail("It prints too many messages.")
        else if synchronized(!closed) then receive(line)
      }
      errors.join(1000)
      val code = process.waitFor()
      fail(if code == 0 then "The script ended. It should keep reading events until its input closes."
      else s"The script stopped with exit code $code.")
    catch case NonFatal(error) => fail(InBackground.message(error))

  /** A child whose parent has ended is not among the descendants any more, so it must be seen while the parent lives.
    */
  private def watchFamily(process: Process): Unit =
    family.add(process.toHandle)
    var task: ScheduledFuture[?] = null
    task = timer.scheduleWithFixedDelay(
      () =>
        // One look that fails must not be the last one.
        Problems.ignore("The next look comes in a moment")(look())
        if family.asScala.forall(!_.isAlive) then task.cancel(false)
      ,
      0,
      40,
      TimeUnit.MILLISECONDS
    )
  private def look(): Unit = family.asScala.toVector.foreach(_.descendants().forEach(family.add(_)))
  private def kill(process: Process): Unit =
    if watched then Problems.ignore("What was seen before is ended all the same")(look())
    process.descendants().iterator().asScala.toVector.foreach(child => Try(child.destroyForcibly()))
    process.destroyForcibly()
    family.asScala.toVector.foreach { member =>
      member.descendants().forEach(child => { child.destroyForcibly(); () })
      Try(member.destroyForcibly())
    }

  private def receive(line: String): Unit =
    // Anything that is not JSON is ordinary debug output.
    if !line.trim.startsWith("{") then note(line)
    else
      Try(JsonParser.parseString(line).getAsJsonObject).toOption match
        case None => note("Not valid JSON: " + line.take(200))
        case Some(message) if Try(message.get("do").getAsString).toOption.contains("done") =>
          synchronized {
            deadline.foreach(_.cancel(false))
            current = None
            next()
          }
        case Some(message) =>
          handling = true
          try act(message)
          finally handling = false

  private def note(line: String): Unit =
    if line.trim.nonEmpty then
      synchronized {
        tail += line.take(500)
        if tail.size > 12 then tail.removeHead()
      }
      log(line.take(500))

  private def lines(stream: java.io.InputStream)(each: String => Unit): Unit =
    val reader = java.io.BufferedReader(java.io.InputStreamReader(stream, UTF_8))
    val line = StringBuilder()
    try
      var char = reader.read()
      while char >= 0 do
        if char == '\n' then
          each(line.toString.stripSuffix("\r"))
          line.clear()
        else if line.length < maxLine then line += char.toChar
        else
          fail("It printed a line longer than 4 MB.")
          line.clear()
        char = reader.read()
      if line.nonEmpty then each(line.toString)
    catch case _: java.io.IOException => ()

  private def fail(reason: String): Unit =
    val output = synchronized {
      if closed then None
      else
        close()
        Some(tail.mkString("\n"))
    }
    output.foreach { text =>
      running.foreach(kill)
      failed(if text.isEmpty then reason else reason + "\n" + text)
    }

  private def close(): Unit =
    closed = true
    queue.clear()
    deadline.foreach(_.cancel(false))

  /** The program, also when it is being started at this moment. */
  private def running: Option[Process] = starting.synchronized(synchronized(child))

  /** Closing the input lets a script finish by itself; what is still alive is ended soon after, also when aivrelon ends
    * in that moment. `gone` hears when nothing of it runs any more, and only then; `stuck` hears once that something of
    * it does not end.
    */
  def stop(gone: () => Unit = () => (), stuck: () => Unit = () => ()): Unit =
    synchronized { if !closed then close() }
    val process = running
    if process.isEmpty then gone()
    process.foreach { process =>
      background(Problems.ignore("The input of a script that ended is closed with it")(process.getOutputStream.close()))
      Threads.lasting(
        "end-plugin",
        () =>
          process.waitFor(300, TimeUnit.MILLISECONDS)
          val family = process.descendants().iterator().asScala.toVector :+ process.toHandle
          kill(process)
          if !PluginScript.ended(family, PluginScript.usualEnd) then
            stuck()
            // A program that waits for a disk ends when the disk answers. Until then the next one stays away.
            Threads.io { () =>
              while !PluginScript.ended(family, 30) do family.foreach(member => Try(member.destroyForcibly()))
              gone()
            }
          else gone()
      )
    }

  /** For closing the app and for replacing the plugin folder. */
  def stopNow(): Boolean = PluginScript.stopNow(Vector(this))

  /** Ends the program and returns everything that has to be gone. */
  private def end(): Vector[ProcessHandle] =
    synchronized { if !closed then close() }
    running.toVector.flatMap { process =>
      val tree = process.descendants().iterator().asScala.toVector :+ process.toHandle
      kill(process)
      tree
    }

object PluginScript:
  /** All of them at once, and one time limit for all: the whole tree must be gone, otherwise Windows does not let the
    * plugin folder be deleted. False when something still runs after that.
    */
  def stopNow(scripts: Vector[PluginScript]): Boolean = ended(scripts.flatMap(_.end()), 2)
  private def ended(programs: Vector[ProcessHandle], seconds: Int): Boolean =
    Problems.ignore("What still runs is counted below")(
      java.util.concurrent.CompletableFuture.allOf(programs.map(_.onExit())*).get(seconds, TimeUnit.SECONDS)
    )
    !programs.exists(_.isAlive)
  private val usualEnd = 10
  private val maxWaiting = 200
  private val maxPerSecond = 300
  private val maxLine = 4 * 1024 * 1024
  private val timer = Threads.scheduled("plugins")

  /** The variables that ordinary programs need, each by its whole name: with a beginning such as "LC_" anybody may name
    * a key. A script that is only being checked gets no others: any of them may hold a key, and what the script prints
    * goes into a report that may be sent to an AI.
    */
  def ordinary(name: String): Boolean = usual(name.toUpperCase(java.util.Locale.ROOT))
  private val usual = Set(
    "PATH",
    "HOME",
    "USER",
    "LOGNAME",
    "SHELL",
    "LANG",
    "LANGUAGE",
    "LC_ALL",
    "LC_CTYPE",
    "LC_COLLATE",
    "LC_MESSAGES",
    "LC_MONETARY",
    "LC_NUMERIC",
    "LC_TIME",
    "LC_ADDRESS",
    "LC_IDENTIFICATION",
    "LC_MEASUREMENT",
    "LC_NAME",
    "LC_PAPER",
    "LC_TELEPHONE",
    "TERM",
    "TZ",
    "TMPDIR",
    "TMP",
    "TEMP",
    "PWD",
    "SYSTEMROOT",
    "SYSTEMDRIVE",
    "WINDIR",
    "COMSPEC",
    "PATHEXT",
    "OS",
    "NUMBER_OF_PROCESSORS",
    "PROCESSOR_ARCHITECTURE",
    "PROCESSOR_ARCHITEW6432",
    "PROCESSOR_IDENTIFIER",
    "PROCESSOR_LEVEL",
    "PROCESSOR_REVISION",
    "PROGRAMFILES",
    "PROGRAMFILES(X86)",
    "PROGRAMW6432",
    "USERNAME",
    "USERPROFILE",
    "HOMEDRIVE",
    "HOMEPATH",
    "APPDATA",
    "LOCALAPPDATA",
    "PROGRAMDATA",
    "PUBLIC",
    "ALLUSERSPROFILE",
    "DISPLAY",
    "WAYLAND_DISPLAY",
    "XDG_RUNTIME_DIR",
    "XDG_CONFIG_HOME",
    "XDG_CACHE_HOME",
    "XDG_DATA_HOME",
    "XDG_DATA_DIRS",
    "JAVA_HOME",
    "PYTHONUTF8",
    "PYTHONUNBUFFERED",
    "PYTHONDONTWRITEBYTECODE",
    "__CF_USER_TEXT_ENCODING"
  )

  private def background(work: => Any): Thread = Threads.io(() => { work; () })

  /** The program for this script. `runtime` from plugin.json wins over the file extension. */
  def command(
    manifest: PluginManifest,
    dir: Path,
    locate: String => Option[String] = PlatformTools.locate
  ): Either[String, Vector[String]] =
    val main = manifest.main.getOrElse("")
    val (names, arguments) = if manifest.runtime.nonEmpty then (Vector(manifest.runtime.head), manifest.runtime.tail)
    else (programs(main), Vector.empty)
    names.iterator.flatMap(locate).nextOption() match
      case Some(program) => Right((program +: arguments) :+ dir.resolve(main).toString)
      case None          => Left(
          s"${names.headOption.getOrElse("The program")} was not found on this computer. Install it, restart aivrelon and turn the plugin on again."
        )

  /** A name as it is. Signs that cannot be seen, that turn the text around them or that the window draws like others
    * are written as their numbers.
    */
  def visible(text: String): String = text.flatMap(char =>
    if char.isControl || char == '…' || Character.getType(char) == Character.FORMAT then f"\\u${char.toInt}%04x"
    else char.toString
  )

  /** The command as one line in which every part can be told from the next. */
  def shown(command: Vector[String]): String =
    command.map(part =>
      if part.nonEmpty && part.forall(char => char.isLetterOrDigit || "-_./\\:=+@,".contains(char)) then part
      else
        "\"" + visible(part.replace("\\", "\\\\").replace("\"", "\\\"").replace("\n", "\\n")) + "\""
    ).mkString(" ")

  def programs(file: String): Vector[String] = file.split('.').last.toLowerCase match
    case "py" => if PlatformTools.windows then Vector("py", "python", "python3") else Vector("python3", "python")
    case "js" | "mjs" | "cjs" => Vector("node")
    case "rb"                 => Vector("ruby")
    case "sh"                 => Vector("sh")
    case _                    => Vector.empty
