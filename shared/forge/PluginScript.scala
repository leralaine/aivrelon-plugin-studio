package forge

import com.google.gson.{JsonObject, JsonParser}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.concurrent.{Executors, ScheduledFuture, TimeUnit}
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.control.NonFatal

/** One running script. It receives one event at a time as a line of JSON and prints actions as lines of JSON.
  * The next event is sent after the script prints {"do":"done"}, so a slow script never gets a growing pile of work.
  *
  * `act` runs on a background thread and returns when the action is finished. `failed` is called once at most.
  */
final class PluginScript(command: Vector[String], dir: Path, answer: FiniteDuration,
                         act: JsonObject => Unit, failed: String => Unit, log: String => Unit):
  import PluginScript.*
  private val queue = mutable.ArrayDeque.empty[JsonObject]
  private val tail = mutable.ArrayDeque.empty[String]
  private var child = Option.empty[Process]
  private var current = Option.empty[JsonObject]
  private var deadline = Option.empty[ScheduledFuture[?]]
  private var closed = false
  @volatile private var handling = false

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
    if !closed && current.isEmpty && queue.nonEmpty then child.foreach { process =>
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
    if late then fail(s"It did not finish the event \"${event.get("event").getAsString}\" in ${answer.toSeconds} seconds. A script prints {\"do\":\"done\"} after every event.")

  private def run(): Unit =
    try
      val builder = ProcessBuilder(command.asJava).directory(dir.toFile)
      val environment = builder.environment()
      PlatformTools.putPath(environment, PlatformTools.search.mkString(java.io.File.pathSeparator))
      Seq("PYTHONUTF8", "PYTHONUNBUFFERED", "PYTHONDONTWRITEBYTECODE").foreach(environment.put(_, "1"))
      val process = builder.start()
      val wanted = synchronized {
        child = Some(process)
        next()
        !closed
      }
      if !wanted then kill(process)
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
      fail(if code == 0 then "The script ended. It should keep reading events until its input closes." else s"The script stopped with exit code $code.")
    catch case NonFatal(error) => fail(InBackground.message(error))

  private def receive(line: String): Unit =
    // Anything that is not JSON is ordinary debug output.
    if !line.trim.startsWith("{") then note(line)
    else Try(JsonParser.parseString(line).getAsJsonObject).toOption match
      case None => note("Not valid JSON: " + line.take(200))
      case Some(message) if Try(message.get("do").getAsString).toOption.contains("done") => synchronized {
        deadline.foreach(_.cancel(false))
        current = None
        next()
      }
      case Some(message) =>
        handling = true
        try act(message) finally handling = false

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
      child.foreach(kill)
      failed(if text.isEmpty then reason else reason + "\n" + text)
    }

  private def close(): Unit =
    closed = true
    queue.clear()
    deadline.foreach(_.cancel(false))

  /** Closing the input lets a script finish by itself; what is still alive is ended soon after. */
  def stop(): Unit =
    synchronized { if !closed then close() }
    child.foreach { process =>
      background(Try(process.getOutputStream.close()))
      timer.schedule((() => kill(process)): Runnable, 300, TimeUnit.MILLISECONDS)
    }

  /** For closing the app and for replacing the plugin folder. */
  def stopNow(): Unit =
    synchronized { if !closed then close() }
    child.foreach { process =>
      // The whole tree must be gone, otherwise Windows does not let the plugin folder be deleted.
      val tree = process.descendants().iterator().asScala.toVector :+ process.toHandle
      kill(process)
      tree.foreach(part => Try(part.onExit().get(2, TimeUnit.SECONDS)))
    }

object PluginScript:
  private val maxWaiting = 200
  private val maxPerSecond = 300
  private val maxLine = 4 * 1024 * 1024
  private val timer = Executors.newSingleThreadScheduledExecutor(work =>
    val thread = new Thread(work, "aivrelon-plugins")
    thread.setDaemon(true)
    thread)

  private def background(work: => Any): Thread = Thread.ofVirtual().start(() => { work; () })
  private def kill(process: Process): Unit =
    process.descendants().iterator().asScala.toVector.foreach(child => Try(child.destroyForcibly()))
    process.destroyForcibly()

  /** The program for this script. `runtime` from plugin.json wins over the file extension. */
  def command(manifest: PluginManifest, dir: Path, locate: String => Option[String] = PlatformTools.locate): Either[String, Vector[String]] =
    val main = manifest.main.getOrElse("")
    val (names, arguments) = if manifest.runtime.nonEmpty then (Vector(manifest.runtime.head), manifest.runtime.tail) else (programs(main), Vector.empty)
    names.iterator.flatMap(locate).nextOption() match
      case Some(program) => Right((program +: arguments) :+ dir.resolve(main).toString)
      case None => Left(s"${names.headOption.getOrElse("The program")} was not found on this computer. Install it, restart aivrelon and turn the plugin on again.")

  def programs(file: String): Vector[String] = file.split('.').last.toLowerCase match
    case "py" => if PlatformTools.windows then Vector("py", "python", "python3") else Vector("python3", "python")
    case "js" | "mjs" | "cjs" => Vector("node")
    case "rb" => Vector("ruby")
    case "sh" => Vector("sh")
    case _ => Vector.empty
