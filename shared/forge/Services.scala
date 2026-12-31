package forge

import java.io.File
import java.nio.file.{Files, Path, Paths}
import java.time.LocalTime
import java.time.format.DateTimeFormatter
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, ExecutorService, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.*

enum CliKind(val displayName: String, val executableName: String):
  case ChatGPT extends CliKind("Codex", "codex")
  case Kimi extends CliKind("Kimi", "kimi")
  case Claude extends CliKind("Claude", "claude")

  def answer(output: String): String = this match
    case CliKind.Kimi =>
      val said =
        output.linesIterator.flatMap(line => Try(com.google.gson.JsonParser.parseString(line).getAsJsonObject).toOption)
          .filter(json => json.has("role") && json.get("role").getAsString == "assistant")
          .flatMap(json => Try(json.get("content").getAsString).toOption).filter(_.nonEmpty).toVector
      if said.isEmpty then output else said.mkString("\n")
    case CliKind.Claude =>
      // Live output is one JSON line for every step, and the last one holds the whole answer.
      if !output.startsWith("{\"type\":") then output
      else
        output.linesIterator.filter(_.contains("\"result\"")).flatMap(line =>
          Try(com.google.gson.JsonParser.parseString(line).getAsJsonObject).toOption
        )
          .filter(json => json.has("type") && json.get("type").getAsString == "result")
          .flatMap(json => Try(json.get("result").getAsString).toOption).toVector.lastOption.getOrElse(output)
    case _ => output

  def versionCommand(executable: String): Seq[String] = Seq(executable, "--version")

  /** Answers one text from standard input, without tools: the text may contain code that somebody else wrote. */
  def promptCommand(executable: String, live: Boolean = false, model: Option[String] = None): Seq[String] = this match
    case CliKind.ChatGPT =>
      Seq(
        executable,
        "exec",
        "--ignore-user-config",
        "--ephemeral",
        "--skip-git-repo-check",
        "--sandbox",
        "read-only",
        "--no-subagents",
        "--no-read-memories",
        "--web-search",
        "disabled",
        "--disable",
        "shell_tool",
        "--disable",
        "apps",
        "--disable",
        "plugins",
        "--color",
        "never",
        "-"
      )
    case CliKind.Kimi =>
      // As text Kimi indents every line of its answer, so the exact text is taken from JSON.
      Seq(executable, "--agent-file", CliRunner.agentFile, "--prompt", "--stdin", "--output-format", "stream-json")
    // Not the plan mode: in it Claude answers with a plan instead of what was asked. It gets no tools and no servers, so it cannot act.
    case CliKind.Claude => Seq(executable, "--print", "--output-format") ++
        (if live then Seq("stream-json", "--verbose", "--include-partial-messages") else Seq("text")) ++
        Seq("--permission-mode", "default", "--strict-mcp-config", "--tools", "") ++
        model.toSeq.flatMap(Seq("--model", _))

object CliLocator:
  private val cache = new ConcurrentHashMap[CliKind, Option[String]]()

  /** A file the person pointed at in the settings. It comes before everything that is found. */
  @volatile var chosen: CliKind => Option[String] = _ => None

  def findExecutable(
    kind: CliKind,
    pathValue: String,
    userHome: String,
    executable: String => Boolean
  ): Option[String] =
    val pathCandidates = pathValue.split(File.pathSeparator).toSeq.filter(_.nonEmpty)
      .flatMap(dir => PlatformTools.executableNames(kind.executableName).map(n => Paths.get(dir, n).toString))
    val standardCandidates = kind match
      case CliKind.ChatGPT =>
        val bundled = "ChatGPT.app/Contents/Resources/codex-cli/CodexCLI.app/Contents/MacOS/codex"
        Seq(
          "/Applications/" + bundled,
          Paths.get(userHome, "Applications", bundled).toString,
          "/Applications/Codex.app/Contents/Resources/codex",
          "/opt/homebrew/bin/codex",
          "/usr/local/bin/codex",
          Paths.get(userHome, ".local", "bin", "codex").toString,
          Paths.get(userHome, ".npm-global", "bin", "codex").toString
        )
      case CliKind.Kimi   => Seq(Paths.get(userHome, ".kimi-code", "bin", kind.executableName).toString)
      case CliKind.Claude => Seq(Paths.get(userHome, ".local", "bin", kind.executableName).toString)
    (pathCandidates ++ standardCandidates).distinct.find(executable)

  def locate(kind: CliKind, refresh: Boolean = false): Option[String] =
    if refresh then cache.remove(kind)
    chosen(kind).filter(path => Try(Files.isExecutable(Paths.get(path))).getOrElse(false)).orElse(cache.computeIfAbsent(
      kind,
      _ =>
        findExecutable(
          kind,
          Option(System.getenv("PATH")).getOrElse(""),
          sys.props("user.home"),
          path => Files.isExecutable(Paths.get(path))
        )
    ))

case class CliResult(
  exitCode: Int,
  stdout: String,
  stderr: String,
  timedOut: Boolean,
  cancelled: Boolean
):
  def combinedOutput: String = Seq(stdout.trim, stderr.trim).filter(_.nonEmpty).mkString("\n")

final class CliExecution(val process: Process, val result: CompletableFuture[CliResult], cancelledFlag: AtomicBoolean)
    extends AiRequest:
  def isCancelled: Boolean = cancelledFlag.get()
  def cancel(): Unit =
    cancelledFlag.set(true)
    CliRunner.end(process, 250)

object CliRunner:
  private val executor: ExecutorService = Threads.cached("cli")

  /** The most that is kept of one stream of a program. More is read and thrown away, so that it never waits for us. */
  val most: Int = 4 * 1024 * 1024
  val cut = "\n[The rest of the output is left out]"

  private[forge] def text(stream: java.io.InputStream): String =
    val bytes = stream.readNBytes(most)
    val more = bytes.length == most && stream.transferTo(java.io.OutputStream.nullOutputStream()) > 0
    String(bytes, java.nio.charset.StandardCharsets.UTF_8) + (if more then cut else "")

  private[forge] def end(process: Process, patience: Long): Unit = Processes.end(process, patience)

  /** Sees everything a program says, as it says it. */
  private final class Heard(stream: java.io.InputStream, heard: (Array[Byte], Int, Int) => Unit)
      extends java.io.FilterInputStream(stream):
    override def read(): Int =
      val one = super.read()
      if one >= 0 then heard(Array(one.toByte), 0, 1)
      one
    override def read(into: Array[Byte], from: Int, length: Int): Int =
      val count = super.read(into, from, length)
      if count > 0 then heard(into, from, count)
      count

  val agentFile = "aivrelon-agent.md"

  /** Kimi has no switch that turns its tools off, but an agent with an empty list of tools has none. */
  private val agent =
    "---\nname: aivrelon-text\ndescription: Answers with text only\ntools: []\n---\nYou answer with text only. You have no tools.\n"

  /** With `watch` the program is asked to say what it does while it works. `silence` ends one that says nothing for so
    * long.
    */
  def prompt(
    kind: CliKind,
    executable: String,
    text: String,
    timeout: Duration = 120.seconds,
    environment: Map[String, String] = Map.empty,
    silence: Option[Duration] = None,
    watch: Option[(String, Boolean) => Unit] = None,
    model: Option[String] = None
  ): CliExecution =
    val directory = Files.createTempDirectory("aivrelon-chat-")
    def clean(): Unit =
      Problems.ignore("A temporary file that stays is emptied by the system")(
        Files.deleteIfExists(directory.resolve(agentFile))
      )
      Problems.ignore("A temporary folder that stays is emptied by the system")(Files.deleteIfExists(directory))
      ()
    try
      if kind == CliKind.Kimi then Files.writeString(directory.resolve(agentFile), agent)
      // Live output of Claude repeats the answer piece by piece: the pieces are watched but not kept, or a long answer would not fit.
      val pieces = kind == CliKind.Claude && watch.nonEmpty
      val task = start(
        kind.promptCommand(executable, watch.nonEmpty, model),
        directory,
        timeout,
        environment,
        Some(text),
        read = kind.answer,
        silence = silence,
        watch = watch,
        onLine = Option.when(pieces)((_: String) => ()),
        keep = line => !pieces || !line.startsWith("{\"type\":\"stream_event\"")
      )
      task.result.whenComplete((_, _) => clean())
      task
    catch
      case error: Exception =>
        clean()
        throw error

  def start(
    command: Seq[String],
    workingDirectory: Path,
    timeout: Duration = 120.seconds,
    environment: Map[String, String] = Map.empty,
    input: Option[String] = None,
    onLine: Option[String => Unit] = None,
    read: String => String = identity,
    silence: Option[Duration] = None,
    watch: Option[(String, Boolean) => Unit] = None,
    keep: String => Boolean = _ => true
  ): CliExecution =
    val builder = Processes.builder(command*)
    builder.directory(workingDirectory.toFile)
    builder.environment().putAll(environment.asJava)
    val process = builder.start()
    input.foreach(text =>
      CompletableFuture.runAsync(
        () =>
          val stream = process.getOutputStream
          try stream.write(text.getBytes(java.nio.charset.StandardCharsets.UTF_8))
          finally stream.close()
        ,
        executor
      )
    )
    val cancelled = AtomicBoolean(false)
    val heardAt = java.util.concurrent.atomic.AtomicLong(System.nanoTime)
    def heard(stream: java.io.InputStream, error: Boolean): java.io.InputStream = Heard(
      stream,
      (bytes, from, count) =>
        heardAt.set(System.nanoTime)
        watch.foreach(tell => Try(tell(String(bytes, from, count, java.nio.charset.StandardCharsets.UTF_8), error)))
    )
    val stdout = CompletableFuture.supplyAsync(
      () =>
        onLine match
          case None          => text(heard(process.getInputStream, false))
          case Some(receive) =>
            val reader = java.io.BufferedReader(java.io.InputStreamReader(
              heard(process.getInputStream, false),
              java.nio.charset.StandardCharsets.UTF_8
            ))
            val kept = StringBuilder()
            var full = false
            // An answer of an AI is one long line of JSON, so a line may be long here, but not endless.
            Lines.of(reader, most).foreach { line =>
              receive(line)
              if !keep(line) then ()
              else if !full && kept.length + line.length <= most then
                if kept.nonEmpty then kept += '\n'
                kept ++= line
              else if !full then
                full = true
                kept ++= cut
            }
            kept.toString
      ,
      executor
    )
    val stderr = CompletableFuture.supplyAsync(() => text(heard(process.getErrorStream, true)), executor)
    val result = CompletableFuture.supplyAsync(
      () =>
        val completed = silence match
          case None        => process.waitFor(timeout.toMillis, TimeUnit.MILLISECONDS)
          case Some(quiet) =>
            val begun = System.nanoTime
            var done = false
            while !done && System.nanoTime - begun < timeout.toNanos && System.nanoTime - heardAt.get < quiet.toNanos do
              done = process.waitFor(500, TimeUnit.MILLISECONDS)
            done
        if !completed then
          end(process, 250)
          process.waitFor(2, TimeUnit.SECONDS)
        val out = Try(stdout.get(3, TimeUnit.SECONDS)).getOrElse("")
        val err = Try(stderr.get(3, TimeUnit.SECONDS)).getOrElse("")
        CliResult(
          if completed then process.exitValue() else -1,
          read(out),
          err,
          timedOut = !completed,
          cancelled = cancelled.get()
        )
      ,
      executor
    )
    new CliExecution(process, result, cancelled)

object AiContext:
  case class Parts(
    activeCode: Option[String] = None,
    database: Option[String] = None,
    terminal: Option[String] = None,
    debug: Option[String] = None
  )

  def buildPrompt(userPrompt: String, parts: Parts): String =
    val sections = Seq(
      parts.activeCode.map(code => s"ACTIVE FILE CODE:\n$code"),
      parts.database.map(data => s"DATABASE SNAPSHOT (read-only):\n$data"),
      parts.terminal.map(output => s"RECENT TERMINAL OUTPUT (read-only):\n$output"),
      parts.debug.map(output => s"DEBUG SESSION SNAPSHOT (read-only):\n$output")
    ).flatten
    (Seq(userPrompt.trim) ++ sections).mkString("\n\n---\n\n")

enum DebugState:
  case Idle, Running, Paused, Finished, Stopped

case class DebugLog(time: String, level: String, message: String)
case class DebugSnapshot(
  state: DebugState,
  eventIndex: Int,
  line: Int,
  variables: Map[String, String],
  logs: Vector[DebugLog],
  breakpoints: Set[Int]
)

final class DebugSession:
  private case class Event(line: Int, message: String, variables: Map[String, String])
  private val events = Vector(
    Event(3, "Release configuration loaded", Map("profile" -> "release", "optimization" -> "0")),
    Event(7, "BuildProfile created", Map("profile" -> "release", "optimization" -> "3")),
    Event(9, "validate() called", Map("this" -> "BuildProfile@2a", "optimization" -> "3")),
    Event(10, "Checking optimization >= 0", Map("optimization" -> "3", "valid" -> "true")),
    Event(14, "Profile validated", Map("profile" -> "release", "valid" -> "true")),
    Event(16, "Result printed", Map("result" -> "Forge: release is ready"))
  )
  private val formatter = DateTimeFormatter.ofPattern("HH:mm:ss.SSS")
  private var state = DebugState.Idle
  private var eventIndex = -1
  private var line = 1
  private var variables = Map.empty[String, String]
  private var logs = Vector.empty[DebugLog]
  private var breakpoints = Set.empty[Int]

  private def log(level: String, message: String): Unit =
    logs = (logs :+ DebugLog(LocalTime.now().format(formatter), level, message)).takeRight(300)

  def start(): Unit =
    state = DebugState.Running
    eventIndex = -1
    line = 1
    variables = Map.empty
    logs = Vector.empty
    log("INFO", "Debug session started · arm64 · JVM 25 host")

  def tick(): Unit =
    if state == DebugState.Running then advance()

  def pause(): Unit =
    if state == DebugState.Running then
      state = DebugState.Paused
      log("DEBUG", s"Paused at main.swift:$line")

  def resume(): Unit =
    if state == DebugState.Paused then
      state = DebugState.Running
      log("DEBUG", "Execution resumed")

  def step(): Unit =
    if state == DebugState.Paused then advance()

  def stop(): Unit =
    if state == DebugState.Running || state == DebugState.Paused then
      state = DebugState.Stopped
      log("INFO", "Debug session stopped by user")

  def toggleBreakpoint(lineNumber: Int): Unit =
    setBreakpoint(lineNumber, !breakpoints.contains(lineNumber))

  def setBreakpoint(lineNumber: Int, enabled: Boolean): Unit =
    if lineNumber < 1 then return
    if enabled then
      if !breakpoints.contains(lineNumber) then
        breakpoints += lineNumber
        log("DEBUG", s"Breakpoint added: main.swift:$lineNumber")
    else if breakpoints.contains(lineNumber) then
      breakpoints -= lineNumber
      log("DEBUG", s"Breakpoint removed: main.swift:$lineNumber")

  private def advance(): Unit =
    if eventIndex + 1 >= events.length then
      state = DebugState.Finished
      log("INFO", "Process finished · exit code 0")
    else
      eventIndex += 1
      val event = events(eventIndex)
      line = event.line
      variables = event.variables
      log("TRACE", s"main.swift:$line · ${event.message}")
      if breakpoints.contains(line) then
        state = DebugState.Paused
        log("DEBUG", s"Breakpoint hit at main.swift:$line")

  def snapshot: DebugSnapshot = DebugSnapshot(state, eventIndex, line, variables, logs, breakpoints)

sealed trait TerminalCommand
object TerminalCommand:
  case object Help extends TerminalCommand
  case object Clear extends TerminalCommand
  case object Pwd extends TerminalCommand
  case object Ls extends TerminalCommand
  case object Date extends TerminalCommand
  case object JavaVersion extends TerminalCommand
  case class CliVersion(kind: CliKind) extends TerminalCommand
  case object DockerPs extends TerminalCommand
  case object DbTables extends TerminalCommand
  case object Run extends TerminalCommand
  case object Debug extends TerminalCommand
  case object AiStatus extends TerminalCommand
  case class Unknown(input: String) extends TerminalCommand

object TerminalParser:
  def parse(raw: String): TerminalCommand = raw.trim.toLowerCase match
    case ""                                 => TerminalCommand.Help
    case "help" | "?"                       => TerminalCommand.Help
    case "clear" | "cls"                    => TerminalCommand.Clear
    case "pwd"                              => TerminalCommand.Pwd
    case "ls" | "ls -la"                    => TerminalCommand.Ls
    case "date"                             => TerminalCommand.Date
    case "java -version" | "java --version" => TerminalCommand.JavaVersion
    case "codex --version" | "codex -V"     => TerminalCommand.CliVersion(CliKind.ChatGPT)
    case "kimi --version" | "kimi -v"       => TerminalCommand.CliVersion(CliKind.Kimi)
    case "claude --version" | "claude -v"   => TerminalCommand.CliVersion(CliKind.Claude)
    case "docker ps"                        => TerminalCommand.DockerPs
    case "db tables" | "show tables"        => TerminalCommand.DbTables
    case "run"                              => TerminalCommand.Run
    case "debug"                            => TerminalCommand.Debug
    case "ai status"                        => TerminalCommand.AiStatus
    case other                              => TerminalCommand.Unknown(other)

object SystemTheme:
  def isDark(): Boolean =
    if PlatformTools.mac then
      answer("/usr/bin/defaults", "read", "-g", "AppleInterfaceStyle").exists(_.trim.equalsIgnoreCase("Dark"))
    else if PlatformTools.linux then
      // The portal is the common way of Linux desktops. GNOME also keeps it in its settings.
      answer(
        "gdbus",
        "call",
        "--session",
        "--dest",
        "org.freedesktop.portal.Desktop",
        "--object-path",
        "/org/freedesktop/portal/desktop",
        "--method",
        "org.freedesktop.portal.Settings.Read",
        "org.freedesktop.appearance",
        "color-scheme"
      ).flatMap(portalSays)
        .orElse(answer(
          "gsettings",
          "get",
          "org.gnome.desktop.interface",
          "color-scheme"
        ).map(_.contains("prefer-dark"))).getOrElse(false)
    else false

  /** The portal answers `(<<uint32 1>>,)`: 1 is dark, 2 is light, 0 says nothing. */
  def portalSays(text: String): Option[Boolean] = "uint32 ([12])".r.findFirstMatchIn(text).map(_.group(1) == "1")
  private def answer(command: String*): Option[String] =
    try
      val process = Processes.builder(command*).start()
      val completed = process.waitFor(400, TimeUnit.MILLISECONDS)
      if process.isAlive then process.destroy()
      Option.when(completed && process.exitValue() == 0)(String(process.getInputStream.readAllBytes()))
    catch
      case error: Exception =>
        // The light look is used then. The check repeats, so it is said once.
        Problems.noteOnce("The system theme cannot be read with " + command.head, error)
        None
