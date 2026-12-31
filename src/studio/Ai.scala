package studio

import forge.*
import com.google.gson.{JsonArray, JsonObject, JsonParser}
import java.util.concurrent.TimeUnit
import java.util.prefs.Preferences
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** Who answers in Studio: one of three programs, or a server that the person added. */
sealed trait Ai:
  def title: String
  /** Where the text goes, for the line under the request. */
  def place: String

object Ai:
  final case class Program(kind: CliKind) extends Ai:
    def title: String = kind.displayName
    def place: String = title
  final case class Server(name: String, base: String, model: String) extends Ai:
    def title: String = name
    def host: String = Try(java.net.URI.create(base).getHost).toOption.filter(_ != null).getOrElse(base)
    def place: String = if Set("localhost", "127.0.0.1", "[::1]")(host) then s"$name on this computer" else s"$name ($host)"

  /** Addresses of well-known servers, so that nobody has to look for them. */
  val known: Vector[(String, String)] = Vector(
    "Ollama" -> "http://127.0.0.1:11434/v1",
    "LM Studio" -> "http://127.0.0.1:1234/v1",
    "llama.cpp" -> "http://127.0.0.1:8080/v1",
    "OpenAI" -> "https://api.openai.com/v1",
    "Anthropic" -> "https://api.anthropic.com/v1",
    "Google Gemini" -> "https://generativelanguage.googleapis.com/v1beta/openai",
    "DeepSeek" -> "https://api.deepseek.com/v1",
    "Mistral" -> "https://api.mistral.ai/v1",
    "OpenRouter" -> "https://openrouter.ai/api/v1")

  val programs: Vector[Program] = CliKind.values.toVector.map(Program(_))
  def installed(ai: Ai): Boolean = ai match
    case Program(kind) => CliLocator.locate(kind, refresh = true).nonEmpty
    case _ => true
  /** How to get a program that is not here. */
  def install(kind: CliKind): String = kind match
    case CliKind.ChatGPT => "ChatGPT answers through Codex. Install the ChatGPT app or Codex from openai.com/codex, open it and sign in. Then come back and try again."
    case CliKind.Kimi => "Install Kimi Code from kimi.com/code, open a terminal, run kimi and sign in. Then come back and try again."
    case CliKind.Claude => "Install Claude Code from claude.com/claude-code, open a terminal, run claude and sign in. Then come back and try again."

  def checked(name: String, base: String, model: String, others: Vector[Server]): Either[String, Server] =
    val made = Server(name.trim, base.trim.stripSuffix("/"), model.trim)
    if made.name.isEmpty || made.name.length > 48 then Left("Give it a name.")
    else if (programs.map(_.title) ++ others.map(_.name)).exists(_.equalsIgnoreCase(made.name)) then Left(s"There is already an AI called ${made.name}.")
    else Try(LocalAI.remoteUrl(made.base, "models")).toEither.left.map(error => if error.isInstanceOf[IllegalArgumentException] && error.getMessage.contains("Use") then error.getMessage.stripPrefix("requirement failed: ") else "This is not an address of a server.")
      .flatMap(_ => if made.model.isEmpty || made.model.length > 512 then Left("Choose a model.") else Right(made))

  def load(prefs: Preferences): Vector[Server] =
    Try(JsonParser.parseString(prefs.get("servers", "[]")).getAsJsonArray.asScala.map(_.getAsJsonObject).map { item =>
      Server(item.get("name").getAsString, item.get("base").getAsString, item.get("model").getAsString)
    }.toVector).getOrElse(Vector.empty)
  /** Only names and addresses. The keys are in `Secrets`. */
  def save(prefs: Preferences, servers: Vector[Server]): Unit =
    val all = JsonArray()
    servers.foreach { server =>
      val item = JsonObject()
      item.addProperty("name", server.name)
      item.addProperty("base", server.base)
      item.addProperty("model", server.model)
      all.add(item)
    }
    prefs.put("servers", all.toString)

  /** The servers of the person. Two Studios may change them at the same moment, so whoever changes them, or their keys,
    * does it alone and with the newest list.
    */
  final class Registry(prefs: Preferences, lock: java.nio.file.Path):
    def load(): Vector[Server] = Ai.load(prefs)
    /** Not for the thread of the window: another Studio may need a moment for the store of the system. */
    def change[A](work: Vector[Server] => (Vector[Server], A)): A = Ai.synchronized {
      java.nio.file.Files.createDirectories(lock.getParent)
      Using.resource(java.nio.channels.FileChannel.open(lock, java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.WRITE)) { channel =>
        channel.lock()
        prefs.sync()
        val before = Ai.load(prefs)
        val (after, result) = work(before)
        if after != before then
          Ai.save(prefs, after)
          prefs.flush()
        result
      }
    }

  /** Writing a plugin may take very long, so only a program that has said nothing for this long is stopped. */
  val silence: FiniteDuration = 20.minutes
  /** Nothing runs longer than this, whatever it says. */
  val patience: FiniteDuration = 12.hours
  private val server: FiniteDuration = 2.hours
  def ask(ai: Ai, text: String, secrets: Secrets, watch: (String, Boolean) => Unit = (_, _) => ()): Either[String, AiRequest] = ai match
    case Program(kind) =>
      CliLocator.locate(kind, refresh = true).toRight(s"${kind.displayName} was not found on this computer.\n\n${install(kind)}").flatMap { program =>
        // A program opened from the Dock does not get the paths of the terminal.
        Try(CliRunner.prompt(kind, program, text, patience, Map("PATH" -> PlatformTools.search.mkString(java.io.File.pathSeparator)),
          silence = Some(silence), watch = Some(watch))).toEither.left.map(InBackground.message)
      }
    case Server(_, base, model) => Right(LocalAI.remotePrompt(base, model, text, () => secrets.read(base), server.toMillis.toInt))

  /** The reason comes first, in one line when the program names it. */
  def refusal(ai: Ai, output: String): String = ai match
    case Program(kind) =>
      val named = output.linesIterator.map(_.trim).filter(_.startsWith("ERROR:")).map(_.stripPrefix("ERROR:").trim).toVector.distinct
      val signIn = "(?i)\\b(401|unauthori[sz]ed|authenticat\\w*|log ?in|sign ?in)\\b".r.findFirstIn(output).nonEmpty
      s"${kind.displayName} could not answer" + (if named.nonEmpty then ": " + named.mkString(" ") else ".") +
        (if signIn then s" It asks you to sign in: open a terminal, run ${kind.executableName}" + (if kind == CliKind.Claude then ", type /login" else "") + " and follow its steps. Then try again here." else "") +
        (if named.nonEmpty then "" else "\n\n" + output.takeRight(1500))
    case Server(name, _, _) => s"$name could not answer.\n\n" + output.take(1500)

  /** A failure without a key has a reason that the server does not know. */
  def keyNote(ai: Ai, secrets: Secrets): String = ai match
    case Server(_, base, _) if secrets.read(base).isEmpty && !secrets.gone(base) => "\n\n" + Secrets.closed
    case _ => ""

/** Keys of servers. They live in the protected store of the system, or in memory until Studio closes when there is none. */
trait Secrets:
  def read(address: String): Option[String]
  /** False when the key will be forgotten with the window. */
  def write(address: String, key: String): Boolean
  def forget(address: String): Unit
  /** There is surely no key for this address. A store that does not open says nothing about that. */
  def gone(address: String): Boolean = read(address).isEmpty

object Secrets:
  def valid(key: String): Boolean = key.nonEmpty && key.length <= 4096 && key.forall(char => char > ' ' && char < 127 && char != '"' && char != '\\' && char != '\'')

  val closed = "The protected store of your system did not say whether it has a key for this address, so none was sent. Unlock it and try again."

  /** Runs a tool of the system. The key goes through standard input: arguments are visible to other programs. */
  private def run(input: String, command: String*): Option[String] = outcome(input, command*).filter(_._1 == 0).map(_._2)
  /** The code of the tool, what it wrote and whether it complained. */
  private def outcome(input: String, command: String*): Option[(Int, String, Boolean)] = Try {
    val process = ProcessBuilder(command*).start()
    val complaint = java.util.concurrent.CompletableFuture.supplyAsync(() => process.getErrorStream.readAllBytes().nonEmpty)
    Using.resource(process.getOutputStream)(_.write(input.getBytes("UTF-8")))
    val answer = java.util.concurrent.CompletableFuture.supplyAsync(() => String(process.getInputStream.readAllBytes(), "UTF-8"))
    if !process.waitFor(20, TimeUnit.SECONDS) then
      process.destroyForcibly()
      None
    else Some((process.exitValue, answer.get(5, TimeUnit.SECONDS).trim, complaint.get(5, TimeUnit.SECONDS)))
  }.toOption.flatten

  private val service = "aivrelon Plugin Studio"
  /** The name under which a key is stored. Two addresses never share one: where a character had to go, a digest of the
    * whole address stands beside it.
    */
  private[studio] def safe(address: String): String =
    val plain = address.filter(char => char < 128 && (char.isLetterOrDigit || ":/.-_[]".contains(char)))
    if plain == address then plain else plain + "#" + java.util.UUID.nameUUIDFromBytes(address.getBytes("UTF-8"))

  def system(prefs: Preferences): Secrets =
    val store: Secrets =
      if PlatformTools.mac then new Secrets:
        def read(address: String) = run("", "/usr/bin/security", "find-generic-password", "-s", service, "-a", safe(address), "-w").filter(_.nonEmpty)
        def write(address: String, key: String) =
          run(s"add-generic-password -U -s \"$service\" -a \"${safe(address)}\" -w \"$key\"\n", "/usr/bin/security", "-i").nonEmpty && read(address).contains(key)
        def forget(address: String) = run("", "/usr/bin/security", "delete-generic-password", "-s", service, "-a", safe(address))
        // This code means that nothing was found; a locked store has others.
        override def gone(address: String) = outcome("", "/usr/bin/security", "find-generic-password", "-s", service, "-a", safe(address)).exists(_._1 == 44)
      else if PlatformTools.windows then new Secrets:
        // Windows encrypts the text so that only this user can read it.
        private def shell(input: String, script: String) = run(input + "\n", "powershell.exe", "-NoProfile", "-NonInteractive", "-Command", script)
        private def place(address: String) = "key." + java.util.UUID.nameUUIDFromBytes(address.getBytes("UTF-8"))
        def read(address: String) = Option(prefs.get(place(address), null)).flatMap(stored => shell(stored,
          "$s = [Console]::In.ReadLine() | ConvertTo-SecureString; [Runtime.InteropServices.Marshal]::PtrToStringUni([Runtime.InteropServices.Marshal]::SecureStringToGlobalAllocUnicode($s))")).filter(_.nonEmpty)
        def write(address: String, key: String) =
          shell(key, "[Console]::In.ReadLine() | ConvertTo-SecureString -AsPlainText -Force | ConvertFrom-SecureString").filter(text => text.nonEmpty && text.length <= Preferences.MAX_VALUE_LENGTH).foreach(prefs.put(place(address), _))
          read(address).contains(key)
        def forget(address: String) =
          prefs.remove(place(address))
          prefs.flush()
        override def gone(address: String) = Try { prefs.sync(); prefs.get(place(address), null) == null }.getOrElse(false)
      else new Secrets:
        def read(address: String) = run("", "secret-tool", "lookup", "service", service, "address", safe(address)).filter(_.nonEmpty)
        def write(address: String, key: String) = run(key, "secret-tool", "store", "--label", service, "service", service, "address", safe(address)).nonEmpty && read(address).contains(key)
        def forget(address: String) = run("", "secret-tool", "clear", "service", service, "address", safe(address))
        // Without the tool nothing was ever stored. It says nothing at all when it finds nothing.
        override def gone(address: String) = PlatformTools.locate("secret-tool").isEmpty ||
          outcome("", "secret-tool", "lookup", "service", service, "address", safe(address)).exists((code, text, complained) => code != 0 && text.isEmpty && !complained)
    WithMemory(store)

  /** Remembers what the store refused, until Studio closes. One thing at a time: a key that is being removed must not take
    * a newer one with it.
    */
  private final class WithMemory(store: Secrets) extends Secrets:
    private val kept = java.util.concurrent.ConcurrentHashMap[String, String]()
    def read(address: String): Option[String] = synchronized(Option(kept.get(address)).orElse(store.read(address)))
    override def gone(address: String): Boolean = synchronized(!kept.containsKey(address) && store.gone(address))
    def write(address: String, key: String): Boolean = synchronized:
      val saved = store.write(address, key)
      if saved then kept.remove(address) else kept.put(address, key)
      saved
    def forget(address: String): Unit = synchronized:
      kept.remove(address)
      store.forget(address)
