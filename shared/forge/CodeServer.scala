package forge

import com.google.gson.{JsonArray, JsonElement, JsonObject, JsonParser}
import java.io.InputStream
import java.net.URI
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** A place in a text: line and column from 0, counted as Java counts characters. */
case class Spot(line: Int, column: Int)
case class TextEdit(from: Spot, until: Spot, text: String)
object TextEdit:
  def offset(text: String, spot: Spot): Int =
    var at = 0
    var line = 0
    while line < spot.line && at >= 0 do
      at = text.indexOf('\n', at) match { case -1 => -1; case found => found + 1 }
      line += 1
    if at < 0 then text.length
    else
      val end = text.indexOf('\n', at) match { case -1 => text.length; case found => found }
      (at + spot.column).min(end).max(at)
  def spot(text: String, offset: Int): Spot =
    val before = text.substring(0, offset.max(0).min(text.length))
    Spot(before.count(_ == '\n'), before.length - before.lastIndexOf('\n') - 1)
  /** How a text is indented: with spaces or not, and how many make one step. */
  def indentation(text: String): (Boolean, Int) =
    val lines = text.linesIterator.toVector
    val steps = lines.map(_.takeWhile(_ == ' ').length).filter(_ > 1)
    (!lines.exists(_.startsWith("\t")), steps.minOption.getOrElse(4))
  /** Every edit speaks of the text as it was, so the last one goes first. */
  def apply(text: String, edits: Vector[TextEdit]): String =
    val places = edits.zipWithIndex.map((edit, index) => (offset(text, edit.from), offset(text, edit.until), index, edit.text)).sortBy(place => (place._1, place._2, place._3))
    val result = StringBuilder()
    var last = 0
    places.foreach { (from, until, _, inserted) =>
      if from >= last then
        result ++= text.substring(last, from) ++= inserted
        last = until.max(from)
    }
    (result ++= text.substring(last)).toString

/** `kind` is a word for the list: function, class, property. */
case class ServerCompletion(label: String, insert: String, kind: String, detail: String, replaces: Option[(Spot, Spot)], raw: JsonObject, more: Boolean)
case class ServerProblem(from: Spot, until: Spot, message: String, code: String, severity: Int, source: String):
  /** Hints, such as an unused name, are not problems. */
  def serious: Boolean = severity <= 2
/** A change the program offers. Some come with a command instead of edits: the program makes them when it is run. */
case class ServerFix(title: String, edits: Map[Path, Vector[TextEdit]], command: Option[JsonObject] = None)
case class ServerPlace(file: Path, at: Spot)

/** A program that knows a language exactly. All answers come later; a lost program answers with nothing. */
trait CodeServer:
  def show(file: Path, text: String): Unit
  def hide(file: Path): Unit
  def complete(file: Path, at: Spot): CompletableFuture[Vector[ServerCompletion]]
  /** What else a chosen word changes in its file, such as an import. */
  def extra(file: Path, at: Spot, item: ServerCompletion): CompletableFuture[Vector[TextEdit]]
  def definition(file: Path, at: Spot): CompletableFuture[Vector[ServerPlace]]
  def references(file: Path, at: Spot): CompletableFuture[Vector[ServerPlace]]
  def describe(file: Path, at: Spot): CompletableFuture[String]
  /** Left says why the name cannot be changed. */
  def rename(file: Path, at: Spot, name: String): CompletableFuture[Either[String, Map[Path, Vector[TextEdit]]]]
  def problems(file: Path): CompletableFuture[Vector[ServerProblem]]
  def fixes(file: Path, problem: ServerProblem): CompletableFuture[Vector[ServerFix]]
  def organize(file: Path, removeOnly: Boolean): CompletableFuture[Vector[TextEdit]]
  /** Ways to rewrite a part of the file: extract, inline. */
  def refactors(file: Path, from: Spot, until: Spot): CompletableFuture[Vector[ServerFix]] = CompletableFuture.completedFuture(Vector.empty)
  def perform(fix: ServerFix): CompletableFuture[Map[Path, Vector[TextEdit]]] = CompletableFuture.completedFuture(fix.edits)
  /** Names of parameters and types that are not written, on lines from `from` up to `until`. */
  def hints(file: Path, from: Int, until: Int): CompletableFuture[Vector[(Spot, String)]] = CompletableFuture.completedFuture(Vector.empty)
  /** Who calls the function at this place, with their names. */
  def callers(file: Path, at: Spot): CompletableFuture[Vector[(String, ServerPlace)]] = CompletableFuture.completedFuture(Vector.empty)
  /** The classes above and below the class at this place. */
  def relatives(file: Path, at: Spot): CompletableFuture[Vector[(String, ServerPlace)]] = CompletableFuture.completedFuture(Vector.empty)
  def alive: Boolean
  def close(): Unit

object CodeServer:
  val patience = 20
  extension (json: JsonObject)
    def child(name: String): Option[JsonObject] = Option(json.get(name)).filter(_.isJsonObject).map(_.getAsJsonObject)
    def items(name: String): Vector[JsonElement] = Option(json.get(name)).filter(_.isJsonArray).toVector.flatMap(_.getAsJsonArray.asScala)
    def word(name: String): Option[String] = Option(json.get(name)).filter(_.isJsonPrimitive).map(_.getAsString)
    def count(name: String): Option[Int] = Option(json.get(name)).filter(_.isJsonPrimitive).flatMap(value => Try(value.getAsInt).toOption)
  extension (json: JsonElement)
    def objects: Vector[JsonObject] = if json == null || json.isJsonNull then Vector.empty else if json.isJsonArray then json.getAsJsonArray.asScala.filter(_.isJsonObject).map(_.getAsJsonObject).toVector else if json.isJsonObject then Vector(json.getAsJsonObject) else Vector.empty
  def obj(fields: (String, Any)*): JsonObject =
    val result = JsonObject()
    fields.foreach((name, value) => result.add(name, json(value)))
    result
  def json(value: Any): JsonElement = value match
    case element: JsonElement => element
    case text: String => com.google.gson.JsonPrimitive(text)
    case number: Int => com.google.gson.JsonPrimitive(number)
    case flag: Boolean => com.google.gson.JsonPrimitive(flag)
    case null => com.google.gson.JsonNull.INSTANCE
    case many: Iterable[?] =>
      val array = JsonArray()
      many.foreach(item => array.add(json(item)))
      array
    case other => com.google.gson.JsonPrimitive(other.toString)

/** The program itself: starts it, reads its messages one by one, and ends it. */
final class ServerProcess(command: Vector[String], root: Path, environment: Map[String, String], received: JsonObject => Unit, ended: () => Unit):
  private val process =
    val builder = ProcessBuilder(command*).directory(root.toFile)
    PlatformTools.putPath(builder.environment(), PlatformTools.search.mkString(java.io.File.pathSeparator))
    environment.foreach((name, value) => builder.environment().put(name, value))
    builder.start()
  /** The last words of the program on its error stream: they say why it failed. */
  private val complaints = scala.collection.mutable.ArrayDeque.empty[String]
  private val listener = Thread.ofPlatform().daemon().name("code-server-errors").start(() =>
    Try {
      val stream = process.getErrorStream
      val line = java.io.ByteArrayOutputStream()
      var next = stream.read()
      while next >= 0 do
        if next == '\n' then
          complaints.synchronized {
            complaints += line.toString(UTF_8).stripTrailing
            if complaints.size > 40 then complaints.removeHead()
          }
          line.reset()
        // A line without an end must not fill the memory.
        else if line.size < 2000 then line.write(next)
        next = stream.read()
    })
  def errors: String =
    listener.join(500)
    complaints.synchronized(complaints.mkString("\n"))
  private val output = process.getOutputStream
  // Writing waits when the program is busy, and the window must not wait with it.
  private val writer = java.util.concurrent.Executors.newSingleThreadExecutor(run => Thread.ofPlatform().daemon().name("code-server-writer").unstarted(run))
  Thread.ofPlatform().daemon().name("code-server").start(() =>
    try Iterator.continually(ServerProcess.read(process.getInputStream)).takeWhile(_.nonEmpty).flatten.foreach(text =>
      Try(JsonParser.parseString(text)).toOption.filter(_.isJsonObject).foreach(message => Try(received(message.getAsJsonObject))))
    catch case error: java.io.IOException => if !closing then Problems.note(command.head, error)
    finally
      // A program that ended by itself has something to say; one that aivrelon closed does not.
      val failed = !closing
      close()
      if failed && errors.nonEmpty then ServerProcess.report(command.head, errors)
      ended())
  def send(bytes: Array[Byte]): Unit = Try(writer.execute(() => Try {
    output.write(bytes)
    output.flush()
  }))
  def alive: Boolean = process.isAlive
  @volatile private var closing = false
  def close(): Unit =
    closing = true
    writer.shutdown()
    val all = process.descendants().iterator.asScala.toVector :+ process.toHandle
    all.foreach(_.destroy())
    CompletableFuture.delayedExecutor(2, TimeUnit.SECONDS).execute(() => all.filter(_.isAlive).foreach(_.destroyForcibly()))

object ServerProcess:
  /** Where the words of a failed program go: the window writes them into its Logs. */
  @volatile var report: (String, String) => Unit = (_, _) => ()
  /** No message of a language server comes near these; more means that the stream is broken. */
  val longestMessage: Int = 64 * 1024 * 1024
  val longestHeader = 8192
  /** One message: headers, an empty line and as many bytes as the header says. */
  def read(in: InputStream): Option[String] =
    var length = -1
    val line = java.io.ByteArrayOutputStream()
    var headers = 0
    while true do
      val next = in.read()
      headers += 1
      // All headers together, not only one line of them.
      if headers > 2 * longestHeader then return None
      if next < 0 then return None
      else if next == '\n' then
        val text = line.toString(UTF_8).trim
        line.reset()
        if text.isEmpty then
          if length >= 0 then
            val bytes = in.readNBytes(length)
            return Option.when(bytes.length == length)(String(bytes, UTF_8))
        else if text.toLowerCase.startsWith("content-length:") then length = text.drop(15).trim.toIntOption.filter(size => size >= 0 && size <= longestMessage).getOrElse(-2)
        if length == -2 then return None
      else if line.size >= longestHeader then return None
      else line.write(next)
    None

/** Waits for answers by their number. */
final class Answers:
  private val open = ConcurrentHashMap[Int, CompletableFuture[JsonObject]]()
  private val counter = AtomicInteger(0)
  def next(): (Int, CompletableFuture[JsonObject]) =
    val id = counter.incrementAndGet()
    val answer = CompletableFuture[JsonObject]()
    open.put(id, answer)
    answer.orTimeout(CodeServer.patience, TimeUnit.SECONDS).whenComplete((_, _) => open.remove(id))
    id -> answer
  def give(id: Int, message: JsonObject): Unit = Option(open.get(id)).foreach(_.complete(message))
  def stop(): Unit = open.values.forEach(_.completeExceptionally(java.io.IOException("The language program ended")))

/** Speaks the Language Server Protocol, which most languages have a program for. */
final class LanguageServer(command: Vector[String], root: Path, languageId: Path => String, options: JsonObject = JsonObject(), ready: LanguageServer => Unit = _ => (), environment: Map[String, String] = Map.empty, settings: Map[String, JsonElement] = Map.empty) extends CodeServer:
  import CodeServer.*
  private val answers = Answers()
  private val shown = ConcurrentHashMap[Path, Integer]()
  private val indented = ConcurrentHashMap[Path, (Boolean, Int)]()
  private val pushed = ConcurrentHashMap[Path, Vector[JsonObject]]()
  @volatile private var abilities = JsonObject()
  @volatile private var lost = false
  /** Called when the program found out more by itself. */
  @volatile var changed: () => Unit = () => ()
  /** Messages that only one program knows. */
  @volatile var notified: (String, JsonObject) => Unit = (_, _) => ()
  private val process = ServerProcess(command, root, environment, receive, () => { lost = true; answers.stop() })
  private val started: CompletableFuture[Unit] = request("initialize", obj("processId" -> ProcessHandle.current().pid().toInt, "rootUri" -> uri(root), "initializationOptions" -> options,
    "workspaceFolders" -> Vector(obj("uri" -> uri(root), "name" -> Option(root.getFileName).fold("project")(_.toString))),
    "capabilities" -> obj(
      "workspace" -> obj("applyEdit" -> true, "configuration" -> true, "workspaceFolders" -> true, "diagnostics" -> obj("refreshSupport" -> true), "workspaceEdit" -> obj("documentChanges" -> true)),
      "window" -> obj("workDoneProgress" -> true),
      "textDocument" -> obj(
        "synchronization" -> obj("didSave" -> true),
        "publishDiagnostics" -> obj("versionSupport" -> false),
        "diagnostic" -> obj("dynamicRegistration" -> true),
        "completion" -> obj("completionItem" -> obj("snippetSupport" -> false, "labelDetailsSupport" -> true, "resolveSupport" -> obj("properties" -> Vector("additionalTextEdits", "detail")))),
        "inlayHint" -> JsonObject(), "callHierarchy" -> JsonObject(), "typeHierarchy" -> JsonObject(),
        "hover" -> obj("contentFormat" -> Vector("plaintext")), "definition" -> obj("linkSupport" -> false), "references" -> JsonObject(), "rename" -> JsonObject(),
        "codeAction" -> obj("codeActionLiteralSupport" -> obj("codeActionKind" -> obj("valueSet" -> Vector("quickfix", "refactor", "refactor.extract", "refactor.inline", "source.organizeImports"))), "resolveSupport" -> obj("properties" -> Vector("edit")), "dataSupport" -> true)))), wait = false)
    .thenAccept { answer =>
      abilities = answer.child("result").flatMap(_.child("capabilities")).getOrElse(JsonObject())
      tell("initialized", JsonObject())
      ready(this)
    }.thenApply(_ => ())

  private def uri(path: Path): String = path.toUri.toASCIIString.stripSuffix("/")
  private def path(uri: String): Option[Path] = Try(Path.of(URI.create(uri))).toOption
  private def write(message: JsonObject): Unit =
    message.addProperty("jsonrpc", "2.0")
    val body = message.toString.getBytes(UTF_8)
    process.send(s"Content-Length: ${body.length}\r\n\r\n".getBytes(UTF_8) ++ body)
  def tell(method: String, params: JsonElement): Unit = write(obj("method" -> method, "params" -> params))
  def request(method: String, params: JsonElement, wait: Boolean = true): CompletableFuture[JsonObject] =
    def ask() =
      val (id, answer) = answers.next()
      if lost then answer.completeExceptionally(java.io.IOException("The language program ended"))
      else write(obj("id" -> id, "method" -> method, "params" -> params))
      answer
    if wait then started.thenCompose(_ => ask()) else ask()
  private def receive(message: JsonObject): Unit = (message.word("method"), message.count("id")) match
    case (None, Some(id)) => answers.give(id, message)
    case (Some("workspace/applyEdit"), _) if message.has("id") =>
      val waiting = applying
      waiting.foreach(_.complete(edits(message.child("params").flatMap(_.child("edit")))))
      write(obj("id" -> message.get("id"), "result" -> obj("applied" -> waiting.nonEmpty)))
    case (Some(method), _) if message.has("id") =>
      // Settings the program asks for. Where it gets none, it keeps its own.
      val result = if method == "workspace/configuration" then json(message.child("params").toVector.flatMap(_.items("items")).map(item => item.objects.headOption.flatMap(wanted => setting(wanted)).orNull)) else json(null)
      write(obj("id" -> message.get("id"), "result" -> result))
      // Some programs tell later that they can be asked, and give every kind of answer a name.
      if method == "client/registerCapability" then message.child("params").toVector.flatMap(_.items("registrations")).flatMap(_.objects).filter(_.word("method").contains("textDocument/diagnostic")).foreach(item =>
        diagnosing.put(item.word("id").getOrElse(""), item.child("registerOptions").flatMap(_.word("identifier")).getOrElse("")))
      if method == "workspace/diagnostic/refresh" then changed()
    case (Some("textDocument/publishDiagnostics"), _) => message.child("params").foreach { params =>
      params.word("uri").flatMap(path).foreach(file => pushed.put(file, params.items("diagnostics").flatMap(_.objects)))
      changed()
    }
    case (Some(method), _) => notified(method, message.child("params").getOrElse(JsonObject()))
    case _ => ()

  /** A setting that was given, or the indentation of the file that the program asks about, so that its edits keep it. */
  private def setting(wanted: JsonObject): Option[JsonElement] = wanted.word("section").flatMap { section =>
    def own = wanted.word("scopeUri").flatMap(path).flatMap(file => Option(indented.get(file)))
    settings.get(section).orElse(
      if section.endsWith(".format.insertSpaces") then own.map(found => json(found._1))
      else if section.endsWith(".format.tabSize") then own.map(found => json(found._2))
      else None)
  }

  private def document(file: Path) = obj("uri" -> uri(file))
  private def position(spot: Spot) = obj("line" -> spot.line, "character" -> spot.column)
  private def at(file: Path, spot: Spot, more: (String, Any)*) = obj((Vector("textDocument" -> document(file), "position" -> position(spot)) ++ more)*)
  private def spot(json: JsonObject) = Spot(json.count("line").getOrElse(0), json.count("character").getOrElse(0))
  private def range(json: JsonObject): Option[(Spot, Spot)] = for from <- json.child("start"); until <- json.child("end") yield spot(from) -> spot(until)
  private def edit(json: JsonObject): Option[TextEdit] = json.child("range").flatMap(range).map((from, until) => TextEdit(from, until, json.word("newText").getOrElse("")))
  private def edits(json: Option[JsonObject]): Map[Path, Vector[TextEdit]] = json.fold(Map.empty) { change =>
    val simple = change.child("changes").toVector.flatMap(_.entrySet.asScala).flatMap(entry => path(entry.getKey).map(_ -> entry.getValue.objects.flatMap(edit)))
    val documents = change.items("documentChanges").flatMap(_.objects).flatMap(item => item.child("textDocument").flatMap(_.word("uri")).flatMap(path).map(_ -> item.items("edits").flatMap(_.objects).flatMap(edit)))
    (simple ++ documents).groupMapReduce(_._1)(_._2)(_ ++ _)
  }
  private def quiet[T](answer: CompletableFuture[T], otherwise: T): CompletableFuture[T] = answer.exceptionally(_ => otherwise)
  private def result(message: JsonObject): JsonElement = message.get("result")

  def show(file: Path, text: String): Unit = started.thenRun(() =>
    indented.put(file, TextEdit.indentation(text))
    val version = shown.merge(file, 1, (before, _) => before + 1)
    if version == 1 then tell("textDocument/didOpen", obj("textDocument" -> obj("uri" -> uri(file), "languageId" -> languageId(file), "version" -> 1, "text" -> text)))
    else tell("textDocument/didChange", obj("textDocument" -> obj("uri" -> uri(file), "version" -> version.toInt), "contentChanges" -> Vector(obj("text" -> text)))))
  def hide(file: Path): Unit = started.thenRun(() => if shown.remove(file) != null then tell("textDocument/didClose", obj("textDocument" -> document(file))))

  def complete(file: Path, at: Spot): CompletableFuture[Vector[ServerCompletion]] = quiet(request("textDocument/completion", this.at(file, at)).thenApply { message =>
    val found = result(message)
    val list = if found != null && found.isJsonObject then found.getAsJsonObject.items("items").flatMap(_.objects) else found.objects
    list.sortBy(item => item.word("sortText").orElse(item.word("label"))).map { item =>
      val change = item.child("textEdit")
      val place = change.flatMap(edit => edit.child("range").orElse(edit.child("replace"))).flatMap(range)
      val label = item.word("label").getOrElse("")
      ServerCompletion(label, change.flatMap(_.word("newText")).orElse(item.word("insertText")).getOrElse(label), LanguageServer.kinds.lift(item.count("kind").getOrElse(0)).getOrElse(""),
        item.child("labelDetails").flatMap(_.word("description")).orElse(item.word("detail")).getOrElse(""), place, item, true)
    }.filter(_.label.nonEmpty)
  }, Vector.empty)
  def extra(file: Path, at: Spot, item: ServerCompletion): CompletableFuture[Vector[TextEdit]] =
    val own = item.raw.items("additionalTextEdits").flatMap(_.objects).flatMap(edit)
    if own.nonEmpty || !abilities.child("completionProvider").exists(_.word("resolveProvider").contains("true")) then CompletableFuture.completedFuture(own)
    else quiet(request("completionItem/resolve", item.raw).thenApply(message => result(message).objects.flatMap(_.items("additionalTextEdits")).flatMap(_.objects).flatMap(edit)), Vector.empty)
  private def places(message: JsonObject): Vector[ServerPlace] = result(message).objects.flatMap { item =>
    for
      file <- item.word("uri").orElse(item.word("targetUri")).flatMap(path)
      from <- item.child("range").orElse(item.child("targetSelectionRange")).flatMap(range)
    yield ServerPlace(file, from._1)
  }
  def definition(file: Path, at: Spot): CompletableFuture[Vector[ServerPlace]] = quiet(request("textDocument/definition", this.at(file, at)).thenApply(places), Vector.empty)
  def references(file: Path, at: Spot): CompletableFuture[Vector[ServerPlace]] =
    quiet(request("textDocument/references", this.at(file, at, "context" -> obj("includeDeclaration" -> true))).thenApply(places), Vector.empty)
  def describe(file: Path, at: Spot): CompletableFuture[String] = quiet(request("textDocument/hover", this.at(file, at)).thenApply { message =>
    def words(content: JsonElement): String =
      if content == null || content.isJsonNull then ""
      else if content.isJsonPrimitive then content.getAsString
      else if content.isJsonArray then content.getAsJsonArray.asScala.map(words).mkString("\n")
      else content.getAsJsonObject.word("value").getOrElse("")
    result(message).objects.headOption.fold("")(found => words(found.get("contents")).replaceAll("(?m)^```\\w*$", "").trim)
  }, "")
  def rename(file: Path, at: Spot, name: String): CompletableFuture[Either[String, Map[Path, Vector[TextEdit]]]] =
    quiet(request("textDocument/rename", this.at(file, at, "newName" -> name)).thenApply { message =>
      val found = edits(result(message).objects.headOption)
      if found.nonEmpty then Right(found) else Left(message.child("error").flatMap(_.word("message")).getOrElse("This name cannot be changed here"))
    }, Left("The language program does not answer"))

  private def raw(problem: ServerProblem) = obj("range" -> obj("start" -> position(problem.from), "end" -> position(problem.until)), "message" -> problem.message, "severity" -> problem.severity, "source" -> problem.source,
    "code" -> problem.code.toIntOption.filter(_ => problem.source == "ts").getOrElse(problem.code))
  private def problem(item: JsonObject): Option[ServerProblem] = item.child("range").flatMap(range).map((from, until) =>
    ServerProblem(from, until, item.word("message").getOrElse(""), item.word("code").getOrElse(""), item.count("severity").getOrElse(1), item.word("source").getOrElse("")))
  private val diagnosing = ConcurrentHashMap[String, String]()
  def problems(file: Path): CompletableFuture[Vector[ServerProblem]] = started.thenCompose { _ =>
    // Newer programs are asked, older ones tell by themselves.
    if abilities.has("diagnosticProvider") || !diagnosing.isEmpty then
      val names = diagnosing.values.asScala.toVector.distinct match { case Vector() => Vector(""); case some => some }
      val parts = names.map { name =>
        val question = obj("textDocument" -> document(file))
        if name.nonEmpty then question.addProperty("identifier", name)
        quiet(request("textDocument/diagnostic", question).thenApply(message => result(message).objects.flatMap(_.items("items")).flatMap(_.objects).flatMap(problem)), Vector.empty)
      }
      CompletableFuture.allOf(parts*).thenApply(_ => parts.flatMap(_.join()).distinct)
    else CompletableFuture.completedFuture(pushed.getOrDefault(file, Vector.empty).flatMap(problem))
  }.exceptionally(_ => Vector.empty)
  private def actions(file: Path, from: Spot, until: Spot, context: JsonObject, commands: Boolean = false): CompletableFuture[Vector[ServerFix]] =
    quiet(request("textDocument/codeAction", obj("textDocument" -> document(file), "range" -> obj("start" -> position(from), "end" -> position(until)), "context" -> context)).thenCompose { message =>
      // Some programs send only the title first.
      val all = result(message).objects.filterNot(_.has("disabled")).take(20).map { action =>
        val title = action.word("title").getOrElse("")
        if action.has("edit") || !action.has("data") then CompletableFuture.completedFuture(ServerFix(title, edits(action.child("edit")), action.child("command").filter(_ => commands && !action.has("edit"))))
        else quiet(request("codeAction/resolve", action).thenApply(answer => ServerFix(title, edits(result(answer).objects.headOption.flatMap(_.child("edit"))))), ServerFix(title, Map.empty))
      }
      CompletableFuture.allOf(all*).thenApply(_ => all.map(_.join()).filter(fix => fix.edits.nonEmpty || fix.command.nonEmpty))
    }, Vector.empty)
  override def refactors(file: Path, from: Spot, until: Spot): CompletableFuture[Vector[ServerFix]] =
    actions(file, from, until, obj("diagnostics" -> Vector.empty, "only" -> Vector("refactor")), commands = true)
  @volatile private var applying = Option.empty[CompletableFuture[Map[Path, Vector[TextEdit]]]]
  override def perform(fix: ServerFix): CompletableFuture[Map[Path, Vector[TextEdit]]] = fix.command.filter(_ => fix.edits.isEmpty) match
    case None => CompletableFuture.completedFuture(fix.edits)
    case Some(command) =>
      // The program answers by asking for the edits to be made, before it says that the command is done.
      val made = CompletableFuture[Map[Path, Vector[TextEdit]]]()
      applying = Some(made)
      quiet(request("workspace/executeCommand", obj("command" -> command.word("command").getOrElse(""), "arguments" -> command.items("arguments")))
        .thenApply(_ => made.getNow(Map.empty)), Map.empty)
  override def hints(file: Path, from: Int, until: Int): CompletableFuture[Vector[(Spot, String)]] =
    if !abilities.has("inlayHintProvider") then super.hints(file, from, until)
    else quiet(request("textDocument/inlayHint", obj("textDocument" -> document(file), "range" -> obj("start" -> position(Spot(from, 0)), "end" -> position(Spot(until, 0))))).thenApply { message =>
      result(message).objects.flatMap { item =>
        val label = item.word("label").getOrElse(item.items("label").flatMap(_.objects).flatMap(_.word("value")).mkString)
        item.child("position").map(spot(_) -> label.trim).filter(_._2.nonEmpty)
      }
    }, Vector.empty)
  /** A function or class of a hierarchy, when it lies in a file and not inside of a library. */
  private def named(item: JsonObject, word: String = ""): Option[(String, ServerPlace)] = for
    file <- item.word("uri").flatMap(path)
    from <- item.child("selectionRange").flatMap(range)
  yield (word + item.word("name").getOrElse(""), ServerPlace(file, from._1))
  private def rooted(method: String, file: Path, at: Spot)(ask: JsonObject => CompletableFuture[Vector[(String, ServerPlace)]]): CompletableFuture[Vector[(String, ServerPlace)]] =
    quiet(request(method, this.at(file, at)).thenCompose(message => result(message).objects.headOption.fold(CompletableFuture.completedFuture(Vector.empty[(String, ServerPlace)]))(ask)), Vector.empty)
  override def callers(file: Path, at: Spot): CompletableFuture[Vector[(String, ServerPlace)]] = rooted("textDocument/prepareCallHierarchy", file, at) { item =>
    request("callHierarchy/incomingCalls", obj("item" -> item)).thenApply(message => result(message).objects.flatMap { call =>
      call.child("from").flatMap(named(_)).map { (name, place) =>
        name -> call.items("fromRanges").flatMap(_.objects).headOption.flatMap(range).fold(place)(found => place.copy(at = found._1))
      }
    })
  }
  override def relatives(file: Path, at: Spot): CompletableFuture[Vector[(String, ServerPlace)]] = rooted("textDocument/prepareTypeHierarchy", file, at) { item =>
    def side(method: String, word: String) = request(method, obj("item" -> item)).thenApply(message => result(message).objects.flatMap(named(_, word)))
    side("typeHierarchy/supertypes", "above: ").thenCombine(side("typeHierarchy/subtypes", "below: "), _ ++ _)
  }
  def fixes(file: Path, problem: ServerProblem): CompletableFuture[Vector[ServerFix]] =
    actions(file, problem.from, problem.until, obj("diagnostics" -> Vector(raw(problem)), "only" -> Vector("quickfix")))
  def organize(file: Path, removeOnly: Boolean): CompletableFuture[Vector[TextEdit]] =
    // TypeScript 7 has a word of its own for taking away what is not used.
    val kinds = abilities.child("codeActionProvider").toVector.flatMap(_.items("codeActionKinds")).map(_.getAsString)
    val kind = Option.when(removeOnly)(kinds.find(_.contains("removeUnusedImports"))).flatten.getOrElse("source.organizeImports")
    actions(file, Spot(0, 0), Spot(0, 0), obj("diagnostics" -> Vector.empty, "only" -> Vector(kind))).thenApply(_.headOption.flatMap(_.edits.values.headOption).getOrElse(Vector.empty))
  def alive: Boolean = !lost && process.alive
  def close(): Unit =
    lost = true
    Try(tell("exit", JsonObject()))
    process.close()

object LanguageServer:
  private val kinds = Vector("", "text", "method", "function", "constructor", "field", "variable", "class", "interface", "module", "property", "unit", "value", "enum", "keyword", "snippet", "color", "file", "reference",
    "folder", "enum member", "constant", "struct", "event", "operator", "type parameter")

/** Speaks with the `tsserver` that comes with TypeScript before version 7. */
final class TypeScriptServer(node: String, script: Path, root: Path) extends CodeServer:
  import CodeServer.*
  private val answers = Answers()
  @volatile private var lost = false
  private val texts = ConcurrentHashMap[Path, String]()
  private val process = ServerProcess(Vector(node, script.toString, "--disableAutomaticTypingAcquisition", "--suppressDiagnosticEvents", "--locale", "en"), root, Map("TSS_LOG" -> ""), message =>
    if message.word("type").contains("response") then message.count("request_seq").foreach(answers.give(_, message)), () => { lost = true; answers.stop() })
  tell("configure", obj("hostInfo" -> "aivrelon", "preferences" -> obj("includeCompletionsForModuleExports" -> true, "includeCompletionsWithInsertText" -> true, "allowIncompleteCompletions" -> true,
    "includePackageJsonAutoImports" -> "auto", "providePrefixAndSuffixTextForRename" -> false)))

  private def write(id: Int, command: String, arguments: JsonObject): Unit =
    process.send((obj("seq" -> id, "type" -> "request", "command" -> command, "arguments" -> arguments).toString + "\n").getBytes(UTF_8))
  private def tell(command: String, arguments: JsonObject): Unit = write(0, command, arguments)
  private def ask(command: String, arguments: JsonObject): CompletableFuture[JsonObject] =
    val (id, answer) = answers.next()
    if lost then answer.completeExceptionally(java.io.IOException("The language program ended")) else write(id, command, arguments)
    answer
  private def name(file: Path): String = file.toString.replace('\\', '/')
  private def at(file: Path, spot: Spot, more: (String, Any)*) = obj((Vector("file" -> name(file), "line" -> (spot.line + 1), "offset" -> (spot.column + 1)) ++ more)*)
  private def spot(json: JsonObject) = Spot(json.count("line").getOrElse(1) - 1, json.count("offset").getOrElse(1) - 1)
  private def change(json: JsonObject): Option[TextEdit] = for from <- json.child("start"); until <- json.child("end") yield TextEdit(spot(from), spot(until), json.word("newText").getOrElse(""))
  private def changes(files: Vector[JsonObject]): Map[Path, Vector[TextEdit]] =
    files.flatMap(item => item.word("fileName").map(file => Path.of(file) -> item.items("textChanges").flatMap(_.objects).flatMap(change))).groupMapReduce(_._1)(_._2)(_ ++ _)
  private def body(message: JsonObject): JsonElement = message.get("body")
  private def quiet[T](answer: CompletableFuture[T], otherwise: T): CompletableFuture[T] = answer.exceptionally(_ => otherwise)

  def show(file: Path, text: String): Unit =
    val before = texts.put(file, text)
    if before == null then
      val kind = file.toString.split('.').last match { case "tsx" => "TSX"; case "jsx" | "js" | "mjs" | "cjs" => "JSX"; case _ => "TS" }
      tell("open", obj("file" -> name(file), "fileContent" -> text, "scriptKindName" -> kind, "projectRootPath" -> name(root)))
    else if before != text then
      val end = TextEdit.spot(before, before.length)
      tell("change", obj("file" -> name(file), "line" -> 1, "offset" -> 1, "endLine" -> (end.line + 1), "endOffset" -> (end.column + 1), "insertString" -> text))
  def hide(file: Path): Unit = if texts.remove(file) != null then tell("close", obj("file" -> name(file)))
  def complete(file: Path, at: Spot): CompletableFuture[Vector[ServerCompletion]] = quiet(ask("completionInfo", this.at(file, at, "includeExternalModuleExports" -> true, "includeInsertTextCompletions" -> true)).thenApply { message =>
    body(message).objects.flatMap(_.items("entries")).flatMap(_.objects).sortBy(_.word("sortText")).map { item =>
      val label = item.word("name").getOrElse("")
      val place = item.child("replacementSpan").flatMap(span => for from <- span.child("start"); until <- span.child("end") yield spot(from) -> spot(until))
      val source = item.items("sourceDisplay").flatMap(_.objects).flatMap(_.word("text")).mkString
      ServerCompletion(label, item.word("insertText").getOrElse(label), item.word("kind").getOrElse(""), if source.nonEmpty then source else item.word("source").getOrElse(""), place, item, item.has("hasAction"))
    }.filter(_.label.nonEmpty)
  }, Vector.empty)
  def extra(file: Path, at: Spot, item: ServerCompletion): CompletableFuture[Vector[TextEdit]] =
    if !item.more then CompletableFuture.completedFuture(Vector.empty)
    else
      val entry = obj("name" -> item.label)
      Vector("source", "data").foreach(key => Option(item.raw.get(key)).foreach(entry.add(key, _)))
      quiet(ask("completionEntryDetails", this.at(file, at, "entryNames" -> Vector(entry))).thenApply(message =>
        changes(body(message).objects.flatMap(_.items("codeActions")).flatMap(_.objects).flatMap(_.items("changes")).flatMap(_.objects)).getOrElse(file, Vector.empty)), Vector.empty)
  private def places(found: Vector[JsonObject]) = found.flatMap(item => for target <- item.word("file"); from <- item.child("start") yield ServerPlace(Path.of(target), spot(from)))
  def definition(file: Path, at: Spot): CompletableFuture[Vector[ServerPlace]] = quiet(ask("definition", this.at(file, at)).thenApply(message => places(body(message).objects)), Vector.empty)
  def references(file: Path, at: Spot): CompletableFuture[Vector[ServerPlace]] =
    quiet(ask("references", this.at(file, at)).thenApply(message => places(body(message).objects.flatMap(_.items("refs")).flatMap(_.objects))), Vector.empty)
  def describe(file: Path, at: Spot): CompletableFuture[String] = quiet(ask("quickinfo", this.at(file, at)).thenApply(message =>
    body(message).objects.headOption.fold("")(info => Vector(info.word("displayString"), info.word("documentation")).flatten.filter(_.nonEmpty).mkString("\n\n"))), "")
  def rename(file: Path, at: Spot, name: String): CompletableFuture[Either[String, Map[Path, Vector[TextEdit]]]] = quiet(ask("rename", this.at(file, at)).thenApply { message =>
    val found = body(message).objects.headOption
    val info = found.flatMap(_.child("info"))
    if !info.exists(_.word("canRename").contains("true")) then Left(info.flatMap(_.word("localizedErrorMessage")).getOrElse("This name cannot be changed here"))
    else Right(found.toVector.flatMap(_.items("locs")).flatMap(_.objects).flatMap(group => group.word("file").map(target => Path.of(target) -> group.items("locs").flatMap(_.objects).flatMap(place =>
      for from <- place.child("start"); until <- place.child("end") yield TextEdit(spot(from), spot(until), place.word("prefixText").getOrElse("") + name + place.word("suffixText").getOrElse(""))))).toMap)
  }, Left("TypeScript does not answer"))
  def problems(file: Path): CompletableFuture[Vector[ServerProblem]] =
    def part(command: String, severity: Option[Int]) = ask(command, obj("file" -> name(file))).thenApply(message => body(message).objects.flatMap { item =>
      val level = severity.getOrElse(if item.word("category").contains("error") then 1 else if item.word("category").contains("warning") then 2 else 4)
      for from <- item.child("start"); until <- item.child("end") yield ServerProblem(spot(from), spot(until), item.word("text").getOrElse(""), item.word("code").getOrElse(""), level, "ts")
    })
    val (syntax, meaning, hints) = (part("syntacticDiagnosticsSync", None), part("semanticDiagnosticsSync", None), part("suggestionDiagnosticsSync", Some(4)))
    quiet(syntax.thenCombine(meaning, _ ++ _).thenCombine(hints, (first: Vector[ServerProblem], second: Vector[ServerProblem]) => first ++ second), Vector.empty)
  def fixes(file: Path, problem: ServerProblem): CompletableFuture[Vector[ServerFix]] = problem.code.toIntOption.fold(CompletableFuture.completedFuture(Vector.empty)) { code =>
    quiet(ask("getCodeFixes", obj("file" -> name(file), "startLine" -> (problem.from.line + 1), "startOffset" -> (problem.from.column + 1), "endLine" -> (problem.until.line + 1), "endOffset" -> (problem.until.column + 1),
      "errorCodes" -> Vector(code))).thenApply(message => body(message).objects.map(fix => ServerFix(fix.word("description").getOrElse(""), changes(fix.items("changes").flatMap(_.objects)))).filter(_.edits.nonEmpty)), Vector.empty)
  }
  def organize(file: Path, removeOnly: Boolean): CompletableFuture[Vector[TextEdit]] =
    quiet(ask("organizeImports", obj("scope" -> obj("type" -> "file", "args" -> obj("file" -> name(file))), "mode" -> (if removeOnly then "RemoveUnused" else "SortAndCombine")))
      .thenApply(message => changes(body(message).objects).getOrElse(file, Vector.empty)), Vector.empty)
  def alive: Boolean = !lost && process.alive
  def close(): Unit =
    lost = true
    process.close()
