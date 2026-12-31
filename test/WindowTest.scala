package studio

import com.sun.net.httpserver.HttpServer
import forge.{PlatformTools, PluginTry, TryOutcome}
import java.net.InetSocketAddress
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, LinkedBlockingQueue, TimeUnit}
import java.util.prefs.Preferences
import javafx.application.Platform
import javafx.scene.{Node, Parent}
import javafx.scene.control.*
import javafx.stage.{Stage, Window}
import org.fxmisc.richtext.CodeArea
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** The whole window, started where nobody sees it. The AI is a small server of the test, and aivrelon is never opened. */
class WindowTest extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(120, "s")
  // So deep in the tree a Mac gives it a file of its own: programs that write into one file at once lose changes.
  private val node = "aivrelon-studio-test/window/settings/" + ProcessHandle.current.pid
  private lazy val prefs = Preferences.userRoot().node(node)
  private lazy val temp = Files.createTempDirectory("aivrelon-window-test-").toRealPath()
  private lazy val home = Files.createDirectories(temp.resolve("plugins"))
  private lazy val requests = PluginTry(temp.resolve("aivrelon"))
  private lazy val program = temp.resolve("program")
  private def target = PluginTry.Target(program, requests.version(program))
  /** The aivrelon of the test looks for what is meant for it. */
  private def taken() = requests.take(program = Some(target))
  private def request(id: String): Option[Path] = Try(scala.util.Using.resource(Files.list(temp.resolve("aivrelon/try2")))(_.iterator().asScala.toVector)).getOrElse(Vector.empty)
    .find(_.getFileName.toString.startsWith(id + "@"))
  private var stage: Stage = null
  private var window: StudioWindow = null
  private var thrown = Vector.empty[Throwable]
  /** What the questions said, and the buttons that answer them. A question without an answer is closed. */
  private var asked = Vector.empty[String]
  private val replies = java.util.concurrent.ConcurrentLinkedQueue[String]()
  /** Runs while a question is open, before it is answered. */
  @volatile private var meanwhile: () => Unit = () => ()
  /** A window stays open until the test closes it. */
  @volatile private var holding = false
  // The AI: every request waits for its answer here.
  private val heard = LinkedBlockingQueue[String]()
  private val answers = LinkedBlockingQueue[String]()
  private val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)

  private def on[A](work: => A): A =
    val done = CompletableFuture[Try[A]]()
    Platform.runLater(() => { done.complete(Try(work)); () })
    done.get(60, TimeUnit.SECONDS).get
  private def waitFor(what: => String)(found: => Boolean): Unit =
    val end = System.nanoTime() + 30_000_000_000L
    while !on(found) do
      if System.nanoTime() > end then
        fail(s"did not happen: $what\nThe window says: ${Try(on(texts.filter(_.length < 300).mkString(" | "))).getOrElse("?")}\nThe questions said: ${asked.mkString(" | ")}\nErrors: ${thrown.mkString(" | ")}")
      Thread.sleep(50)
  private def nodes(node: Node): Vector[Node] = node +: (node match
    case scroll: ScrollPane => Option(scroll.getContent).toVector.flatMap(nodes)
    case split: SplitPane => split.getItems.asScala.toVector.flatMap(nodes)
    case parent: Parent => parent.getChildrenUnmodifiable.asScala.toVector.flatMap(nodes)
    case _ => Vector.empty)
  private def all = nodes(stage.getScene.getRoot)
  private def texts = all.collect { case one: Labeled if one.getText != null => one.getText; case one: TextArea => one.getText }
  private def says(part: String) = texts.exists(_.contains(part))
  private def button(title: String) = all.collectFirst { case one: Button if one.getText == title.replace("…", "...") => one }
  private def visible(title: String) = button(title).exists(_.isVisible)
  private def press(title: String): Unit =
    waitFor(title + " can be pressed")(button(title).exists(one => one.isVisible && !one.isDisabled))
    on(button(title).get.fire())
  private def field = all.collectFirst { case one: TextArea if one.getAccessibleText == "Request to the AI" => one }.get
  private def editor = all.collectFirst { case one: CodeArea => one }.get
  private def file(name: String, text: String) = s"=== FILE: $name ===\n$text\n=== END ===\n"

  /** The person opens every changed file, as the question wants it. */
  private var looking = true
  private def lookAtAll(pane: Node): Unit = nodes(pane).collectFirst { case one: ListView[?] if one.getAccessibleText == "Changed files" => one }.foreach { list =>
    list.getItems.asScala.indices.foreach { index =>
      list.getSelectionModel.select(index)
      nodes(pane).collectFirst { case one: Button if one.getText == "Next part" => one }.foreach(next => while next.isVisible && !next.isDisabled do next.fire())
    }
  }
  private val watcher: javafx.collections.ListChangeListener[Window] = change =>
    while change.next() do change.getAddedSubList.asScala.toVector.foreach {
      case opened: Stage if opened ne stage =>
        opened.setOpacity(0)
        val later = javafx.animation.PauseTransition(javafx.util.Duration.millis(150))
        later.setOnFinished(_ => if opened.isShowing then
          asked :+= nodes(opened.getScene.getRoot).collect { case one: Labeled => one.getText }.mkString("\n")
          meanwhile()
          if looking then lookAtAll(opened.getScene.getRoot)
          (Option(replies.poll()), opened.getScene.getRoot) match
            case (Some(title), pane: DialogPane) => pane.getButtonTypes.asScala.find(_.getText == title) match
              case Some(kind) => pane.lookupButton(kind).asInstanceOf[Button].fire()
              case None =>
                asked :+= "NO BUTTON " + title
                opened.hide()
            case _ => if !holding then opened.hide())
        later.play()
      case _ => ()
    }

  private var realHome = ""
  override def beforeAll(): Unit =
    // Studio tells aivrelon in the home folder what it is saving: not in the one of the person who runs the tests.
    // Java finds the place of the settings once, with the first look, and keeps it: that must not be a folder of a test.
    Preferences.userRoot()
    realHome = System.getProperty("user.home")
    System.setProperty("user.home", temp.toString)
    server.setExecutor(java.util.concurrent.Executors.newVirtualThreadPerTaskExecutor())
    server.createContext("/v1/", exchange =>
      val body = String(exchange.getRequestBody.readAllBytes(), "UTF-8")
      heard.put(com.google.gson.JsonParser.parseString(body).getAsJsonObject.getAsJsonArray("messages").get(0).getAsJsonObject.get("content").getAsString)
      val message = com.google.gson.JsonPrimitive(answers.take()).toString
      val data = s"""{"choices":[{"message":{"content":$message}}]}""".getBytes("UTF-8")
      exchange.sendResponseHeaders(200, data.length)
      exchange.getResponseBody.write(data)
      exchange.close())
    server.start()
    Ai.save(prefs, Vector(Ai.Server("Test AI", s"http://127.0.0.1:${server.getAddress.getPort}/v1", "m")))
    prefs.put("provider", "Test AI")
    Files.writeString(program, "")
    prefs.put("aivrelon", program.toString)
    requests.installedAt(program, requests.version(program))
    Try(Platform.startup(() => ()))
    Platform.setImplicitExit(false)
    on {
      Thread.currentThread.setUncaughtExceptionHandler((_, error) => thrown :+= error)
      Window.getWindows.addListener(watcher)
      stage = Stage()
      stage.setOpacity(0)
      window = StudioWindow(stage, home, requests, prefs, (_, _) => ())
      window.show()
    }
  override def afterAll(): Unit =
    Try(on {
      window.close()
      Window.getWindows.removeListener(watcher)
      Window.getWindows.asScala.toVector.foreach(_.hide())
    })
    server.stop(0)
    System.setProperty("user.home", realHome)
    Try(prefs.removeNode())
    Try(scala.util.Using.resource(Files.walk(temp))(_.iterator().asScala.toVector.reverse).foreach(Files.delete))
  override def beforeEach(context: BeforeEach): Unit =
    asked = Vector.empty
    replies.clear()
    meanwhile = () => ()
    holding = false
    looking = true
  override def afterEach(context: AfterEach): Unit =
    // A test that failed in the middle leaves neither a question nor a request to the next ones.
    Try(on {
      Window.getWindows.asScala.collect { case one: Stage if (one ne stage) && one.isShowing => one }.toVector.foreach(_.hide())
      button("Stop the AI").filter(one => one.isVisible && !one.isDisabled).foreach { stop =>
        stop.fire()
        // The small server of the test waits for this.
        answers.offer("")
      }
    })
    val found = thrown
    thrown = Vector.empty
    found.headOption.foreach(error => fail("an error on the window thread: " + error + "\n" + error.getStackTrace.take(12).mkString("\n")))

  /** A new plugin, opened as from the list on the left. */
  private def opened(id: String)(fill: Path => Unit): Workspace =
    val made = Workspace.create(home, id)(fill)
    on {
      val list = all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Your plugins" => one.asInstanceOf[ListView[Path]] }.get
      list.getItems.add(made.folder)
      list.getSelectionModel.select(made.folder)
    }
    waitFor(id + " is opened")(says(made.folder.toString))
    on0 = made.folder
    made
  private def choose(name: String): Unit =
    on(all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Files" => one.asInstanceOf[ListView[String]] }.get.getSelectionModel.select(name))
    waitFor(name + " is open")(Try(Files.readString(on0.resolve(name))).toOption.contains(editor.getText))
  /** The folder of the open plugin. */
  private var on0: Path = null
  private def ask(words: String): String =
    on(field.setText(words))
    press("Send")
    val prompt = heard.poll(30, TimeUnit.SECONDS)
    assert(prompt != null, "the AI was not asked")
    prompt
  private def python = Vector("python3", "python").exists(PlatformTools.locate(_).nonEmpty)
  private val simple = """{"id":"one","name":"One","version":"1.0.0","api":1,"commands":[{"id":"a","title":"A","insert":"x"}]}"""
  private val script = """{"id":"one","name":"One","version":"1.0.0","api":1,"main":"main.py"}"""
  private val loop = "import json, sys\nfor line in sys.stdin:\n    e = json.loads(line)\n    print('{\"do\":\"done\"}', flush=True)\n"

  test("P1-03: a file saved while the AI writes is not replaced, and other edits do not disturb") {
    val space = opened("race") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
    }
    ask("Change a")
    Files.writeString(space.folder.resolve("a.txt"), "mine\n")
    answers.put("Done.\n" + file("a.txt", "from the AI"))
    waitFor("the answer is refused")(says("a.txt changed after you sent the request"))
    assertEquals(Files.readString(space.folder.resolve("a.txt")), "mine\n")
    assertEquals(asked, Vector.empty)
    // The words of a request without an answer are not lost, and the AI may be asked again.
    on(field.clear())
    ask("Half an answer")
    answers.put("=== FILE: a.txt ===\nhalf")
    waitFor("the words are back")(field.getText == "Half an answer")
    // The open file has an edit that is not saved yet, and the answer is about another one.
    ask("Change a again")
    on(editor.appendText("\n"))
    replies.add("Save only")
    answers.put(file("a.txt", "from the AI"))
    waitFor("the answer is saved")(Files.readString(space.folder.resolve("a.txt")) == "from the AI\n")
    assertEquals(Files.readString(space.folder.resolve("plugin.json")), simple, "nobody agreed to save this file")
    assertEquals(on(editor.getText), simple + "\n")
    assert(on(says("Not checked yet") || says("Changed since the last check")))
    press("Undo AI change")
    waitFor("the change is undone")(Files.readString(space.folder.resolve("a.txt")) == "mine\n")
  }

  test("P1-03: a file changed while the question is open is not replaced") {
    val space = opened("late") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
    }
    ask("Change a")
    meanwhile = () => { Files.writeString(space.folder.resolve("a.txt"), "mine\n"); () }
    replies.add("Save and check")
    answers.put(file("a.txt", "from the AI"))
    waitFor("the answer is refused")(says("a.txt changed after you sent the request"))
    assertEquals(Files.readString(space.folder.resolve("a.txt")), "mine\n")
  }

  test("P1-04: a change of plugin.json alone names the program that the check starts") {
    val space = opened("starts-another") { folder =>
      Files.writeString(folder.resolve("plugin.json"), script)
      Files.writeString(folder.resolve("main.py"), loop)
    }
    var hidden = Double.NaN
    meanwhile = () => Window.getWindows.asScala.toVector.filter(_ ne stage).flatMap(one => nodes(one.getScene.getRoot)).collect {
      case one: ScrollPane if nodes(one).exists { case words: Labeled => String.valueOf(words.getText).contains("starts this program"); case _ => false } => one
    }.lastOption.foreach(one => hidden = one.getContent.getLayoutBounds.getHeight - one.getViewportBounds.getHeight)
    ask("Use another program")
    answers.put(file("plugin.json", script.replace(""""main"""", """"runtime":["sh","-x"],"main"""")))
    waitFor("the question is closed")(asked.nonEmpty && says("The changes were not saved."))
    assert(asked.head.contains("starts this program") && (asked.head.contains(".exe\" -x " + space.folder.resolve("main.py")) || asked.head.contains("sh -x " + space.folder.resolve("main.py"))), asked.head)
    assert(hidden <= 0, s"$hidden points of the command are below the edge")
    assertEquals(Files.readString(space.folder.resolve("plugin.json")), script)
  }

  test("P2-02, P3-01: an old check is not trusted, and words are not lost") {
    assume(python, "Python is not installed")
    val space = opened("stale") { folder =>
      Files.writeString(folder.resolve("plugin.json"), script)
      Files.writeString(folder.resolve("main.py"), "import json, sys, time\ntime.sleep(1.5)\nraise ValueError('first version')\n")
    }
    replies.add("Start and check")
    press("Check")
    waitFor("the check runs")(says("Checking…"))
    assert(asked.head.contains("Start this program?") && asked.head.contains(space.folder.resolve("main.py").toString), asked.head)
    Files.writeString(space.folder.resolve("main.py"), loop)
    waitFor("the old result is not shown as new")(says("Changed since the last check"))
    assert(!on(visible("Fix with AI")))
    val prompt = ask("Go on")
    assert(!prompt.contains("RESULT OF THE LAST CHECK"), "an old report went to the AI")
    answers.put("Fine.")
    waitFor("the answer is there")(says("Fine."))
    press("Check")
    waitFor("the new version is fine")(says("No problems found"))
    assertEquals(asked.size, 1, "the same program is not asked about twice")
    asked = Vector.empty
    on(editor.appendText(" "))
    waitFor("an edit that is not saved is not checked")(says("Changed since the last check"))
    // Another program changed the open file, and the person does not want to replace it: nothing is sent or lost.
    on(editor.replaceText(script + " "))
    Files.writeString(space.folder.resolve("plugin.json"), script + "\n\n")
    on(field.setText("My long request"))
    press("Send")
    waitFor("the question about the file is closed")(asked.nonEmpty)
    assertEquals(on(field.getText), "My long request")
    assertEquals(heard.size, 0)
    on(editor.replaceText(script + "\n\n"))
    on(field.clear())
  }

  test("P2-03: every saved version is sent until it is stopped or refused") {
    val space = opened("trial")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    def waits = request("one").nonEmpty
    press("Try in aivrelon")
    waitFor("Stop updating is offered")(visible("Stop updating"))
    waitFor("it is sent")(waits)
    val first = taken().head
    assertEquals(first.id, "one")
    requests.answer(first, TryOutcome.Installed)
    waitFor("the answer is told")(says("aivrelon installed this plugin from your folder"))
    Files.writeString(space.folder.resolve("more.txt"), "x")
    waitFor("the new version is sent")(waits)
    // An answer to the first version says nothing about the second one.
    requests.answer(first, TryOutcome.Declined)
    Thread.sleep(1500)
    assert(on(visible("Stop updating")))
    press("Stop updating")
    waitFor("the request is taken back")(!waits)
    Files.writeString(space.folder.resolve("more.txt"), "xyz")
    Thread.sleep(2500)
    assert(!waits)
    press("Try in aivrelon")
    waitFor("it is tried again")(visible("Stop updating"))
    waitFor("it is sent again")(waits)
    requests.answer(taken().head, TryOutcome.Declined)
    waitFor("a no ends it")(!visible("Stop updating") && says("answered with no"))
    // Another plugin on the screen: what aivrelon has not installed yet is taken back.
    press("Try in aivrelon")
    waitFor("it is sent once more")(waits)
    val last = taken().head
    opened("other")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    waitFor("aivrelon is told")(requests.withdrawn(last))
  }

  test("A check never starts a program of another plugin or one that nobody saw") {
    assume(python, "Python is not installed")
    val slow = opened("slow") { folder =>
      Files.writeString(folder.resolve("plugin.json"), script)
      Files.writeString(folder.resolve("main.py"), "import time\ntime.sleep(4)\n")
    }
    replies.add("Start and check")
    press("Check")
    waitFor("the check runs")(says("Checking…"))
    ask("Change it")
    replies.add("Save and check")
    answers.put(file("notes.txt", "x"))
    waitFor("another check waits")(Files.exists(slow.folder.resolve("notes.txt")))
    val other = opened("marker") { folder =>
      Files.writeString(folder.resolve("plugin.json"), script)
      Files.writeString(folder.resolve("main.py"), "open('ran', 'w').close()\n")
    }
    waitFor("the first check has ended")(!says("Checking…"))
    Thread.sleep(1500)
    assert(!Files.exists(other.folder.resolve("ran")))
    asked = Vector.empty
    press("Check")
    waitFor("the question is closed")(asked.nonEmpty && says("Not checked"))
    assert(!Files.exists(other.folder.resolve("ran")))
    // A simple plugin becomes a script while the AI writes about another file, and once more while the answer is read.
    val turned = opened("turned") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("main.py"), "open('ran', 'w').close()\n")
    }
    asked = Vector.empty
    ask("Write notes")
    Files.writeString(turned.folder.resolve("plugin.json"), script)
    answers.put(file("notes.txt", "x"))
    waitFor("the program is named")(asked.exists(_.contains("starts this program")))
    waitFor("nothing is saved")(says("The changes were not saved."))
    Files.writeString(turned.folder.resolve("plugin.json"), simple)
    asked = Vector.empty
    on(field.clear())
    ask("Write notes")
    replies.add("Save and check")
    meanwhile = () => { if !asked.exists(_.contains("Start this program?")) then Files.writeString(turned.folder.resolve("plugin.json"), script); () }
    answers.put(file("notes.txt", "x"))
    waitFor("the check asks by itself")(asked.exists(_.contains("Start this program?")) && says("Not checked"))
    assert(!Files.exists(turned.folder.resolve("ran")))
  }

  test("Stop check also stops the check that waits, and Save only starts nothing that waits") {
    assume(python, "Python is not installed")
    val space = opened("queue") { folder =>
      Files.writeString(folder.resolve("plugin.json"), script)
      Files.writeString(folder.resolve("main.py"), "open('runs', 'a').write('x')\nimport time\ntime.sleep(4)\n")
    }
    def runs = if Files.exists(space.folder.resolve("runs")) then Files.size(space.folder.resolve("runs")) else 0L
    replies.add("Start and check")
    press("Check")
    waitFor("the program runs")(runs == 1)
    ask("Write notes")
    replies.add("Save and check")
    answers.put(file("notes.txt", "x"))
    waitFor("another check waits")(Files.exists(space.folder.resolve("notes.txt")))
    press("Stop check")
    waitFor("it has stopped")(says("The check was stopped"))
    Thread.sleep(1500)
    assertEquals(runs, 1L, "the check that waited started the program")
    // A check goes on and another one waits: Save only ends both before the new script is written.
    press("Check")
    waitFor("the program runs again")(runs == 2)
    ask("Write notes")
    replies.add("Save and check")
    answers.put(file("notes.txt", "y"))
    waitFor("another check waits again")(Files.readString(space.folder.resolve("notes.txt")).startsWith("y"))
    ask("Change the script")
    replies.add("Save only")
    answers.put(file("main.py", "open('new', 'w').close()"))
    waitFor("the script is saved")(Files.readString(space.folder.resolve("main.py")).contains("'new'"))
    Thread.sleep(1500)
    assert(!Files.exists(space.folder.resolve("new")), "the new script was started")
    assertEquals(runs, 2L)
    // The command is the same and the program is another one, so the next check asks before it starts it.
    val before = asked.count(_.contains("Start this program?"))
    press("Check")
    waitFor("the check asks again")(asked.count(_.contains("Start this program?")) > before)
    assert(!Files.exists(space.folder.resolve("new")), "it was started without a yes")
  }

  test("Save only stops the updates of aivrelon, and the question says what they do") {
    val space = opened("updates") { folder =>
      Files.writeString(folder.resolve("plugin.json"), """{"id":"one","name":"One","version":"1.0.0","api":1,"jar":"one.jar","class":"a.One"}""")
      Files.writeString(Files.createDirectories(folder.resolve("src/a")).resolve("One.java"), "class One {}")
    }
    press("Try in aivrelon")
    waitFor("it is sent")(request("one").nonEmpty)
    val first = taken().head
    requests.answer(first, TryOutcome.Installed)
    waitFor("it is installed")(says("aivrelon installed this plugin from your folder"))
    asked = Vector.empty
    ask("Change it")
    replies.add("Save only")
    answers.put(file("src/a/One.java", "class One { }"))
    waitFor("it is saved")(Files.readString(space.folder.resolve("src/a/One.java")).contains("{ }"))
    assert(asked.head.contains("aivrelon starts it there") && asked.head.contains("stops the updates first"), asked.head)
    assert(requests.withdrawn(first))
    Thread.sleep(2500)
    assert(request("one").isEmpty && !on(visible("Stop updating")))
  }

  test("Save and check leaves an edit in another file in the editor") {
    val space = opened("apart") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
      Files.writeString(folder.resolve("b.txt"), "old\n")
    }
    choose("a.txt")
    ask("Change b")
    on(editor.appendText("mine\n"))
    replies.add("Save and check")
    answers.put(file("b.txt", "new"))
    waitFor("the check is over")(Files.readString(space.folder.resolve("b.txt")) == "new\n" && !says("Checking…") && says("Changed since the last check"))
    assertEquals(Files.readString(space.folder.resolve("a.txt")), "old\n")
    assertEquals(on(editor.getText), "old\nmine\n")
    on(editor.replaceText("old\n"))
  }

  test("Delete, Replace and Undo never touch what the person did not see") {
    val odd = Array[Byte](1, -1, -2, 0)
    val space = opened("unseen") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
    }
    val path = space.folder.resolve("a.txt")
    def now = Files.readAllBytes(path).toVector
    choose("a.txt")
    on(editor.appendText("mine\n"))
    Files.write(path, odd)
    press("Delete")
    waitFor("Delete is refused")(asked.exists(_.contains("The file was not deleted")))
    assertEquals(now, odd.toVector)
    // Another version comes while the question about the first one is open.
    Files.writeString(path, "theirs\n")
    asked = Vector.empty
    meanwhile = () => { if asked.last.contains("Replace the newer") then Files.write(path, odd); () }
    replies.add("Replace")
    press("Check")
    waitFor("the second version is told")(asked.exists(_.contains("The file was not saved")))
    assertEquals(now, odd.toVector)
    assertEquals(on(editor.getText), "old\nmine\n")
    meanwhile = () => ()
    // Undo: the file of the AI became something that cannot be shown.
    Files.writeString(path, "old\nmine\n")
    choose("plugin.json")
    ask("Write c")
    replies.add("Save only")
    answers.put(file("c.txt", "new"))
    val made = space.folder.resolve("c.txt")
    waitFor("c is saved")(Files.exists(made))
    Files.write(made, odd)
    asked = Vector.empty
    press("Undo AI change")
    waitFor("Undo is refused")(asked.exists(text => text.contains("Nothing was undone") && text.contains("c.txt")))
    assertEquals(Files.readAllBytes(made).toVector, odd.toVector)
    Files.writeString(made, "theirs")
    asked = Vector.empty
    replies.add("Undo")
    press("Undo AI change")
    waitFor("it is undone")(!Files.exists(made))
    assert(asked.head.contains("c.txt"), asked.head)
  }

  test("What is sent is what was shown") {
    opened("exact")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    on(editor.appendText("\n\n"))
    on(field.setText("Look at it"))
    var shown = ""
    meanwhile = () => shown = nodes(Window.getWindows.asScala.filter(_ ne stage).last.getScene.getRoot).collectFirst { case one: TextArea if one.getAccessibleText == "Everything that is sent" => one.getText }.getOrElse("")
    replies.add("Send this")
    press("What is sent…")
    val prompt = heard.poll(30, TimeUnit.SECONDS)
    assertEquals(prompt, shown)
    assert(prompt.contains(simple + "\n\n") && prompt.contains("Look at it"))
    assert(asked.head.contains("http://127.0.0.1:"), asked.head)
    answers.put("Fine.")
    waitFor("the answer is there")(says("Fine."))
    assertEquals(on(field.getText), "")
    // Words that were typed while the request failed stay, and those of the request return.
    ask("first words")
    on(field.setText("second words"))
    answers.put("=== FILE: a.txt ===\nhalf")
    waitFor("both are there")(field.getText == "first words\n\nsecond words")
    on(field.clear())
    // Stop wins over an answer.
    ask("third words")
    press("Stop")
    answers.put(file("a.txt", "late"))
    waitFor("it has stopped")(field.getText == "third words")
    on(field.clear())
  }

  test("A new plugin starts only the program that was shown, and one without its file is explained") {
    def create(words: String, more: String): Unit =
      press("New plugin")
      waitFor("the start page is there")(all.exists { case one: TextArea => one.getAccessibleText == "Your idea"; case _ => false })
      on(all.collectFirst { case one: TextArea if one.getAccessibleText == "Your idea" => one }.get.setText(words))
      press("Create with AI")
      assert(heard.poll(30, TimeUnit.SECONDS) != null)
      answers.put(file("plugin.json", script.replace("\"one\"", "\"brand-new\"")) + more)
    assume(python, "Python is not installed")
    replies.add("Save and check")
    create("Without a file", "")
    waitFor("the mistake is told")(says("The plugin has a problem"))
    assert(on(texts.exists(_.contains("main.py"))))
    // The folder is taken while the question is open: the command is another one, so the check asks.
    asked = Vector.empty
    meanwhile = () => { if asked.last.contains("Save these changes?") then Files.createDirectories(home.resolve("brand-new-2")); () }
    replies.add("Save and check")
    create("With a file", file("main.py", "open('ran', 'w').close()"))
    waitFor("the check asks")(asked.exists(text => text.contains("Start this program?") && text.contains("brand-new-3")))
    waitFor("nothing runs")(says("Not checked"))
    assert(!Files.exists(home.resolve("brand-new-3/ran")))
  }

  test("What another program wrote is not replaced when Studio cannot show it") {
    val odd = Array[Byte](1, -1, -2, 0)
    val space = opened("odd") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
      Files.writeString(folder.resolve("b.txt"), "old\n")
    }
    choose("a.txt")
    ask("Change b")
    on(editor.appendText("mine\n"))
    Files.write(space.folder.resolve("a.txt"), odd)
    answers.put(file("b.txt", "new"))
    waitFor("the answer was shown")(says("The changes were not saved."))
    def now = Files.readAllBytes(space.folder.resolve("a.txt")).toVector
    assertEquals(now, odd.toVector)
    asked = Vector.empty
    press("Check")
    waitFor("Studio refuses")(asked.exists(_.contains("a.txt is not what you opened")))
    assertEquals(now, odd.toVector)
    assertEquals(on(editor.getText), "old\nmine\n")
    replies.add("Save a copy")
    press("Check")
    waitFor("the copy is there")(Files.exists(space.folder.resolve("a-copy.txt")))
    assertEquals(Files.readString(space.folder.resolve("a-copy.txt")), "old\nmine\n")
    assertEquals(now, odd.toVector)
  }

  test("A failed Delete keeps the text, and drafts stay with their plugin") {
    assume(!PlatformTools.windows, "needs a folder that cannot be written to")
    val space = opened("keep") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(Files.createDirectories(folder.resolve("sub")).resolve("notes.txt"), "old\n")
    }
    choose("sub/notes.txt")
    on(editor.appendText("mine\n"))
    val sub = space.folder.resolve("sub")
    val rights = Files.getPosixFilePermissions(sub)
    Files.setPosixFilePermissions(sub, java.nio.file.attribute.PosixFilePermissions.fromString("r-xr-xr-x"))
    try
      replies.add("Delete")
      press("Delete")
      waitFor("the failure is told")(asked.size == 2)
      assert(asked.head.contains("did not save"), asked.head)
      assertEquals(on(editor.getText), "old\nmine\n")
      assert(on(editor.isUndoAvailable))
    finally Files.setPosixFilePermissions(sub, rights)
    on(field.setText("about the first plugin"))
    opened("second")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    assertEquals(on(field.getText), "")
    on(all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Your plugins" => one.asInstanceOf[ListView[Path]] }.get.getSelectionModel.select(space.folder))
    waitFor("the words are back")(field.getText == "about the first plugin")
    on(field.clear())
  }

  test("The result of a check goes to the AI only when the person sends it") {
    assume(python, "Python is not installed")
    opened("report") { folder =>
      Files.writeString(folder.resolve("plugin.json"), script)
      Files.writeString(folder.resolve("main.py"), "print('-'.join(['only', 'a', 'run', 'says', 'this']))\nraise ValueError('broken')\n")
    }
    replies.add("Start and check")
    press("Check")
    waitFor("the problem is shown")(says("The plugin has a problem"))
    val plain = ask("What is this?")
    assert(!plain.contains("RESULT OF THE LAST CHECK") && !plain.contains("only-a-run-says-this"), "nobody agreed to send the result")
    answers.put("A plugin.")
    waitFor("the answer is there")(says("A plugin.") && visible("Fix with AI"))
    press("Fix with AI")
    val prompt = heard.poll(30, TimeUnit.SECONDS)
    assert(prompt.contains("RESULT OF THE LAST CHECK") && prompt.contains("only-a-run-says-this"))
    answers.put("Nothing to change.")
    waitFor("it is over")(says("Nothing to change."))
  }

  test("A very long change can be saved only after all of it was shown") {
    val space = opened("long") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
    }
    var before = Option.empty[Boolean]
    var after = Option.empty[Boolean]
    var shown = ""
    meanwhile = () =>
      val pane = Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getScene.getRoot.isInstanceOf[DialogPane] => one.getScene.getRoot.asInstanceOf[DialogPane] }.get
      def save = pane.lookupButton(pane.getButtonTypes.asScala.find(_.getText == "Save only").get)
      before = Some(save.isDisabled)
      val next = nodes(pane).collectFirst { case one: Button if one.getText == "Next part" => one }.get
      while !next.isDisabled do next.fire()
      shown = nodes(pane).collectFirst { case one: CodeArea => one.getText }.get
      after = Some(save.isDisabled)
    ask("Write a lot")
    replies.add("Save only")
    answers.put(file("a.txt", (1 to 60000).map(n => s"line $n").mkString("\n") + "\nthe very end"))
    waitFor("it is saved")(Files.size(space.folder.resolve("a.txt")) > 400000)
    assertEquals((before, after), (Some(true), Some(false)))
    assert(shown.contains("the very end"))
  }

  test("Looking at what is sent saves nothing and starts nothing") {
    val space = opened("look")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    val file = space.folder.resolve("plugin.json")
    on(editor.appendText("\n\n"))
    on(field.setText("Look at it"))
    press("What is sent…")
    waitFor("it is shown")(asked.nonEmpty)
    assert(asked.head.contains("plugin.json is not saved yet"), asked.head)
    assertEquals(Files.readString(file), simple)
    assert(heard.isEmpty && on(editor.getText) == simple + "\n\n" && on(field.getText) == "Look at it")
    on(field.clear())
  }

  test("Save only waits until the updates are really stopped, also the second time") {
    val space = opened("stubborn")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    press("Try in aivrelon")
    waitFor("it is sent")(request("one").nonEmpty)
    taken()
    // Nobody can write down that the updates have ended.
    val tried = temp.resolve("aivrelon/tried")
    val aside = temp.resolve("aivrelon/tried-aside")
    Files.createDirectories(tried)
    Files.move(tried, aside)
    Files.writeString(tried, "in the way")
    (1 to 2).foreach { number =>
      ask("Change it " + number)
      replies.add("Save only")
      answers.put(file("a.txt", "new"))
      waitFor("the words are back " + number)(field.getText == "Change it " + number && says("Nothing was saved: aivrelon could not be told"))
      assert(!Files.exists(space.folder.resolve("a.txt")), "saved in spite of the updates")
      on(field.clear())
    }
    // Save and check has to wait for the same, and the question says why.
    asked = Vector.empty
    ask("Change it once more")
    replies.add("Save and check")
    answers.put(file("a.txt", "new"))
    waitFor("nothing is saved")(field.getText == "Change it once more")
    assert(asked.head.contains("could not be told yet"), asked.head)
    assert(!Files.exists(space.folder.resolve("a.txt")))
    on(field.clear())
    // Studio tries again by itself and may make the folder at this very moment, so nothing is moved back.
    Files.delete(tried)
    ask("Change it now")
    replies.add("Save only")
    answers.put(file("a.txt", "new"))
    waitFor("it is saved")(Files.exists(space.folder.resolve("a.txt")))
  }

  test("An aivrelon that Studio does not know gets a plugin only after a question, and no updates by itself") {
    val space = opened("unknown")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    val program = Path.of(prefs.get("aivrelon", ""))
    Files.setLastModifiedTime(program, java.nio.file.attribute.FileTime.fromMillis(1000))
    try
      press("Try in aivrelon")
      waitFor("it asks")(asked.nonEmpty)
      assert(asked.head.contains("even if you switched it off"), asked.head)
      assert(!on(visible("Stop updating")))
      replies.add("Send")
      press("Try in aivrelon")
      val old = temp.resolve("aivrelon/try/one")
      waitFor("it is sent the old way")(Files.exists(old))
      val copy = requests.take().head.folder
      assertNotEquals(copy, space.folder)
      assert(!on(visible("Stop updating")), "nothing goes there by itself")
      Files.writeString(space.folder.resolve("more.txt"), "x")
      waitFor("it is said")(says("Press Try to send it"))
      assert(!Files.exists(copy.resolve("more.txt")), "an older one would read what nobody sent")
      // It was started and has told what it can do: that changes nothing until the person presses Try.
      requests.installedAt(program, requests.version(program))
      Files.writeString(space.folder.resolve("more.txt"), "xy")
      Thread.sleep(2500)
      assert(!Files.exists(old) && request("one").isEmpty)
      press("Try in aivrelon")
      waitFor("now it gets the updates")(request("one").nonEmpty && visible("Stop updating"))
      taken()
      // Another version takes its place: the person agreed to the one before.
      Files.setLastModifiedTime(program, java.nio.file.attribute.FileTime.fromMillis(2000))
      Files.writeString(space.folder.resolve("more.txt"), "xyz")
      waitFor("the updates end")(says("Another aivrelon was installed meanwhile") && !visible("Stop updating"))
      assert(!Files.exists(old) && request("one").isEmpty)
    finally requests.installedAt(program, requests.version(program))
  }

  test("What a Studio that ended has sent is taken back by the next one") {
    val folder = Files.createDirectories(temp.resolve("left"))
    Files.writeString(folder.resolve("plugin.json"), simple)
    val sent = requests.request("one", folder, Some(target))
    def note(owner: String, one: forge.TryRequest) = Vector(owner, one.id, one.turn, one.route, one.updates, folder, one.folder).mkString("\n")
    val notes = Files.createDirectories(temp.resolve("notes"))
    Files.writeString(notes.resolve("a"), note("999999999 long ago", sent))
    // One that another Studio looks after stays.
    Files.writeString(notes.resolve("b"), note(forge.PluginWriting.here, sent.copy(route = "another")))
    val next = on(Updates(requests, notes, _ => (), () => ()))
    waitFor("it is taken back")(requests.withdrawn(sent) && !Files.exists(notes.resolve("a")))
    assert(!next.unsettled(folder))
    assert(Files.exists(notes.resolve("b")) && !requests.withdrawn(sent.copy(route = "another")))
    // aivrelon had it already and may be asking: the next Studio, and the one after it, know that.
    requests.answer(sent, TryOutcome.Superseded)
    assertEquals(next.settled(temp.resolve("elsewhere")), Right(()))
    assert(!requests.withdrawn(sent.copy(route = "another")))
    assert(next.elsewhere(folder) && !next.elsewhere(temp.resolve("elsewhere")))
    // Before files are saved that nobody may start, no Studio may send them.
    assertEquals(next.settled(folder), Right(()))
    assert(requests.withdrawn(sent.copy(route = "another")) && !Files.exists(notes.resolve("b")))
    on(next.close())
    // The last looks of a window that is closed do nothing.
    on(next.heard(None, Workspace.Look(Vector.empty, None)))
  }

  test("A result is old when a program wrote as many bytes and put the time back") {
    val space = opened("sly") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "one")
    }
    press("Check")
    waitFor("it is fine")(says("No problems found"))
    val path = space.folder.resolve("a.txt")
    val time = Files.getLastModifiedTime(path)
    Files.write(path, "two".getBytes, java.nio.file.StandardOpenOption.WRITE)
    Files.setLastModifiedTime(path, time)
    waitFor("it is seen")(says("Changed since the last check"))
    // The editor and aivrelon hear of it too.
    choose("a.txt")
    press("Try in aivrelon")
    waitFor("it is sent")(request("one").nonEmpty)
    taken()
    Files.write(path, "six".getBytes, java.nio.file.StandardOpenOption.WRITE)
    Files.setLastModifiedTime(path, time)
    waitFor("the editor shows it")(editor.getText == "six")
    waitFor("aivrelon gets it")(request("one").nonEmpty)
    press("Stop updating")
  }

  test("What is typed or changed while a request is looked at is neither saved nor sent") {
    val space = opened("behind") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "one")
    }
    on(field.setText("Look at it"))
    replies.add("Send this")
    meanwhile = () => editor.appendText("\n")
    press("What is sent…")
    waitFor("it is refused")(says("nothing was sent"))
    assertEquals(Files.readString(space.folder.resolve("plugin.json")), simple)
    on(editor.replaceText(simple))
    // Another file, and an edit that was there from the beginning: nothing is written before all is compared.
    on(editor.appendText("\n"))
    replies.add("Send this")
    meanwhile = () => { Files.writeString(space.folder.resolve("a.txt"), "two"); () }
    on(window.toString)
    press("What is sent…")
    waitFor("it is refused again")(asked.size == 2 && says("nothing was sent"))
    Thread.sleep(500)
    assertEquals(Files.readString(space.folder.resolve("plugin.json")), simple)
    assert(heard.isEmpty)
    on(editor.replaceText(simple))
    on(field.clear())
  }

  test("A picture that was replaced is not deleted without saying so") {
    val space = opened("picture") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.write(folder.resolve("a.png"), Array[Byte](1, -1, 2))
    }
    val path = space.folder.resolve("a.png")
    def open() = on(all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Files" => one.asInstanceOf[ListView[String]] }.get.getSelectionModel.select("a.png"))
    open()
    waitFor("it is not shown")(editor.getText == "This file is not text.")
    Thread.sleep(500)
    press("Delete")
    waitFor("it asks")(asked.size == 1)
    assert(!asked.head.contains("Another program"), asked.head)
    Files.write(path, Array[Byte](1, -1, 3))
    Thread.sleep(2500)
    press("Delete")
    waitFor("it asks again")(asked.size == 2)
    assert(asked.last.contains("Another program may have changed"), asked.last)
    replies.add("Delete")
    press("Delete")
    waitFor("it is deleted")(!Files.exists(path) && editor.getText == simple)
  }

  test("Do not save stops what waits for the end of a check") {
    val space = opened("waiting") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
    }
    ask("Write a")
    replies.add("Save only")
    // Pressed the moment it can be: what stops the earlier check has not told the window yet that it is done.
    var pressed = 0
    val stop = on(button("Stop the AI").get)
    val found: javafx.beans.value.ChangeListener[String] = (_, _, text) => if text == "Do not save" then
      pressed += 1
      stop.fire()
    on(stop.textProperty.addListener(found))
    try
      answers.put(file("a.txt", "new"))
      waitFor("the words are back")(pressed == 1 && field.getText == "Write a" && says("The changes were not saved"))
      assert(!Files.exists(space.folder.resolve("a.txt")), "saved in spite of the person")
    finally on(stop.textProperty.removeListener(found))
    on(field.clear())
  }

  test("Without an AI nothing can be sent, and the window says what to do") {
    opened("nobody")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    on(field.setText("Write a"))
    assert(!on(button("Send").get.isDisabled))
    val box = all.collectFirst { case one: ComboBox[?] if one.getAccessibleText == "AI" && one.getScene != null => one.asInstanceOf[ComboBox[Ai]] }.get
    val before = box.getValue
    on(box.setValue(null))
    // The line with the words and the button is shown or hidden as a whole.
    def told = button("Look again").exists(_.getParent.isVisible) && says("No AI is chosen.")
    try assert(on(button("Send").get.isDisabled && told))
    finally on(box.setValue(before))
    assert(on(!button("Send").get.isDisabled && !button("Look again").get.getParent.isVisible))
    assert(heard.isEmpty)
    on(field.clear())
  }

  test("Earlier requests can be left out") {
    val space = opened("history")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    ask("my private example")
    answers.put("Only words.")
    waitFor("the notice names it")(says("Only words.") && says("your earlier request"))
    press("Forget earlier requests")
    waitFor("the notice does not")(!visible("Forget earlier requests") && !texts.exists(text => text.contains("your earlier request") && !text.startsWith("The AI will not")))
    assert(!ask("Another thing").contains("my private example"))
    answers.put("Fine.")
    waitFor("it is over")(says("Fine."))
    assert(space.files.nonEmpty)
  }

  test("Enter in the question about changes does nothing, and the question counts the files") {
    opened("enter") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "one")
      Files.writeString(folder.resolve("b.txt"), "two")
    }
    var defaults = Vector("?")
    var before = Vector.empty[Boolean]
    meanwhile = () =>
      val pane = Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getScene.getRoot.isInstanceOf[DialogPane] => one.getScene.getRoot.asInstanceOf[DialogPane] }.get
      defaults = pane.getButtonTypes.asScala.toVector.filter(kind => pane.lookupButton(kind).asInstanceOf[Button].isDefaultButton).map(_.getText)
      before = pane.getButtonTypes.asScala.toVector.filter(_.getText.startsWith("Save")).map(kind => pane.lookupButton(kind).isDisabled)
    ask("Tidy up")
    answers.put(file("a.txt", "new") + "=== DELETE: b.txt ===\n")
    waitFor("the words are back")(field.getText == "Tidy up")
    assertEquals(defaults, Vector.empty)
    // A file that was not opened cannot be saved: also a short one, and one that is deleted.
    assertEquals(before, Vector(true, true))
    assert(asked.exists(text => text.contains("Deleted: b.txt") && text.contains("Still to open: b.txt")), asked)
    assert(asked.exists(_.contains("2 files: 1 changed, 1 deleted")), asked)
    on(field.clear())
  }

  test("A key is not taken to another server") {
    opened("keys")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    var left = "?"
    val arrived = LinkedBlockingQueue[Option[String]]()
    val second = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    second.createContext("/", exchange =>
      arrived.put(Option(exchange.getRequestHeaders.getFirst("Authorization")))
      exchange.sendResponseHeaders(200, 2)
      exchange.getResponseBody.write("{}".getBytes)
      exchange.close())
    second.start()
    holding = true
    meanwhile = () =>
      val inside = nodes(Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getTitle.endsWith("Your own AI") => one }.get.getScene.getRoot)
      val key = inside.collectFirst { case one: PasswordField => one }.get
      key.setText("sk-1234567890")
      inside.collectFirst { case one: ComboBox[?] if one.getAccessibleText == "Known servers" => one.asInstanceOf[ComboBox[String]] }.get.setValue("Mistral")
      left = key.getText
      // The address is changed by hand, and one more letter does not make it a key for that server.
      val address = inside.collectFirst { case one: TextField if one.getAccessibleText == "Address" => one }.get
      key.setText("sk-1234567890")
      address.setText(s"http://127.0.0.1:${second.getAddress.getPort}/v1")
      key.appendText("1")
      // The first press takes the key away.
      val load = inside.collectFirst { case one: Button if one.getText == "Load models" => one }.get
      load.fire()
      left += key.getText
      // So does another owner in the path of the same server.
      key.setText("sk-1234567890")
      address.setText(address.getText.replace("/v1", "/other/v1"))
      load.fire()
      left += key.getText
      // Only the next press really asks that server.
      load.fire()
    on(all.collectFirst { case one: Button if one.getAccessibleText == "Add or change your own AI" => one }.get.fire())
    waitFor("the window was looked at")(left != "?")
    assertEquals(left, "")
    try
      assertEquals(arrived.poll(30, TimeUnit.SECONDS), None, "the key of the first server")
      assert(arrived.isEmpty)
    finally
      second.stop(0)
      on(Window.getWindows.asScala.collect { case one: Stage if one.getTitle.endsWith("Your own AI") => one }.toVector.foreach(_.hide()))
  }

  test("A note that cannot be read stops what would trust it, until it is old") {
    val notes = Files.createDirectories(temp.resolve("bad-notes"))
    val note = Files.writeString(notes.resolve("a"), "999999999 long ago\none")
    val folder = temp.resolve("anything")
    val next = on(Updates(requests, notes, _ => (), () => ()))
    assert(next.settled(folder).left.exists(_.contains(note.toString)), next.settled(folder).toString)
    assert(next.unsettled(folder))
    Files.setLastModifiedTime(note, java.nio.file.attribute.FileTime.fromMillis(System.currentTimeMillis - 2L * 24 * 60 * 60 * 1000))
    assertEquals(next.settled(folder), Right(()))
    assert(!next.unsettled(folder) && !Files.exists(note))
    // One that still names its folder holds up only that one, whatever else is wrong with it.
    val here = Files.createDirectories(temp.resolve("named"))
    Files.write(notes.resolve("b"), s"999999999 long ago\none\nmany\nroute\nperhaps\n$here\n$here".getBytes("UTF-8") :+ (-1).toByte)
    assert(next.settled(here).left.exists(_.contains(notes.resolve("b").toString)))
    assertEquals(next.settled(folder), Right(()))
    on(next.close())
  }

  test("Save only in one Studio ends the updates of another one from the same folder") {
    val space = opened("shared")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    press("Try in aivrelon")
    waitFor("it is sent")(request("one").nonEmpty)
    taken()
    // The other Studio has the same notes and saves in the same folder.
    val other = on(Updates(requests, home.resolve(".tries"), _ => (), () => ()))
    assertEquals(other.settled(space.folder), Right(()))
    Files.writeString(space.folder.resolve("plugin.json"), simple.replace("1.0.0", "2.0.0"))
    waitFor("the updates end here")(says("Another Plugin Studio saved in this folder") && !visible("Stop updating"))
    Thread.sleep(1500)
    assertEquals(request("one"), None)
    // What aivrelon had before may still be a question there, and that is known after a new start.
    val later = on(Updates(requests, home.resolve(".tries"), _ => (), () => ()))
    assert(later.settled(space.folder).isRight && later.mayAsk(space.folder))
    // Try goes on as before, under another name.
    press("Try in aivrelon")
    waitFor("it is sent again")(request("one").nonEmpty)
    press("Stop updating")
    on { other.close(); later.close() }
  }

  test("A question that was open when Studio ended is remembered until it is answered") {
    val folder = Files.createDirectories(temp.resolve("asking"))
    Files.writeString(folder.resolve("plugin.json"), simple)
    val notes = temp.resolve("asking-notes")
    val sent = requests.request("one", folder, Some(target))
    assert(taken().contains(sent))
    Files.createDirectories(notes)
    Files.writeString(notes.resolve("a"), Vector("999999999 long ago", sent.id, sent.turn, sent.route, sent.updates, folder, sent.folder).mkString("\n"))
    def start() = on(Updates(requests, notes, _ => (), () => ()))
    val first = start()
    waitFor("it is taken back")(requests.withdrawn(sent) && !Files.exists(notes.resolve("a")))
    assert(first.mayAsk(folder) && !first.unsettled(folder))
    on(first.close())
    // As if its program had ended too: the next one waits for the answer in its place.
    val left = scala.util.Using.resource(Files.list(notes))(_.iterator().asScala.toVector).find(_.getFileName.toString.startsWith("asked-")).get
    Files.writeString(left, ("999999999 long ago" +: Files.readString(left).split("\n", -1).toVector.tail).mkString("\n"))
    val second = start()
    waitFor("it is still known")(second.mayAsk(folder))
    requests.answer(sent, TryOutcome.Installed)
    on(second.question)()
    assert(!second.mayAsk(folder))
    on(second.close())
    assertEquals(scala.util.Using.resource(Files.list(notes))(_.iterator().asScala.map(_.getFileName.toString).filterNot(_.startsWith(".")).toVector), Vector.empty)
  }

  test("Stop during the preparation of a request says that nothing was sent") {
    opened("early") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      (1 to 8).foreach(number => Files.writeString(folder.resolve(s"$number.txt"), "x" * 500000))
    }
    on(field.setText("Look at it"))
    on {
      button("Send").get.fire()
      button("Stop the AI").get.fire()
    }
    waitFor("it is said")(says("Stopped. Nothing was sent, and your words are still here."))
    assertEquals(on(field.getText), "Look at it")
    assertEquals(heard.poll(1, TimeUnit.SECONDS), null)
    on(field.clear())
  }

  test("What Fix sends is shown while another question is typed, and no Enter sends it") {
    opened("both")(folder => { Files.writeString(folder.resolve("plugin.json"), simple.replace("1.0.0", "one")); () })
    press("Check")
    waitFor("it has a problem")(visible("Fix with AI"))
    on(field.setText("Another question"))
    var shown = Vector.empty[String]
    var defaults = 0
    meanwhile = () =>
      val pane = Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getScene.getRoot.isInstanceOf[DialogPane] => one.getScene.getRoot.asInstanceOf[DialogPane] }.get
      shown :+= nodes(pane).collectFirst { case one: TextArea if one.getAccessibleText == "Everything that is sent" => one.getText }.get
      if pane.getButtonTypes.asScala.filter(_.getText == "Send this").exists(pane.lookupButton(_).asInstanceOf[Button].isDefaultButton) then defaults += 1
    press("What Fix sends…")
    waitFor("the repair is shown")(shown.size == 1)
    press("What is sent…")
    waitFor("the question is shown")(shown.size == 2)
    assert(shown.head.contains("Fix the problems from the last check.") && shown.head.contains("RESULT OF THE LAST CHECK") && !shown.head.contains("Another question"))
    assert(shown(1).contains("Another question") && !shown(1).contains("RESULT OF THE LAST CHECK"))
    assertEquals(defaults, 0)
    assertEquals(on(field.getText), "Another question")
    on(field.clear())
  }

  test("Two answers that wait at one plugin are both there") {
    val first = opened("answers") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
    }
    def go(to: Path) =
      on(all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Your plugins" => one.asInstanceOf[ListView[Path]] }.get.getSelectionModel.select(to))
      waitFor("it is open")(says(to.toString))
    var second = Option.empty[Path]
    Vector("a", "b").foreach { name =>
      ask("Write " + name)
      if second.isEmpty then second = Some(opened("answers-other")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () }).folder) else go(second.get)
      answers.put(file(name + ".txt", "new"))
      waitFor("it is told")(says("Open answers to look at the answer"))
      go(first.folder)
      waitFor("it is offered")(visible("Look at the answer"))
    }
    def offers = all.collect { case one: Button if one.getText == "Look at the answer" && !one.isDisabled => one }
    assertEquals(on(offers.size), 2)
    assert(on(says("Write a") && says("Write b")))
    replies.add("Save only")
    on(offers.last.fire())
    waitFor("the second is saved")(Files.exists(first.folder.resolve("b.txt")))
    assertEquals(Files.readString(first.folder.resolve("a.txt")), "old\n")
    replies.add("Save only")
    press("Look at the answer")
    waitFor("the first is saved")(Files.readString(first.folder.resolve("a.txt")) == "new\n")
  }

  test("The words and modules of a port stay until the plugin is made") {
    on(button("New plugin").get.fire())
    val source = temp.resolve("jetbrains")
    PortSamples.outline(source)
    Files.createDirectories(source.resolve("core"))
    def words(pane: Node) = nodes(pane).collectFirst { case one: TextArea if one.getAccessibleText == "What matters to you" => one }
    def pane = Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getScene.getRoot.isInstanceOf[DialogPane] => one.getScene.getRoot.asInstanceOf[DialogPane] }.get
    var seen = ""
    var default = true
    meanwhile = () => if asked.last.contains("will go to") then
      default = pane.getButtonTypes.asScala.filter(_.getText == "Port with AI").exists(pane.lookupButton(_).asInstanceOf[Button].isDefaultButton)
      words(pane).foreach(_.setText("+core\n+ Only the list"))
    replies.add("Port with AI")
    on(window.portFrom(source))
    assert(heard.poll(30, TimeUnit.SECONDS).contains("Only the list"))
    assert(!default)
    answers.put("I cannot do that.\n=== FILE: plugin.json ===\nhalf")
    waitFor("the failure says it")(asked.exists(text => text.contains("Nothing was ported") && text.contains("is kept")))
    meanwhile = () => words(pane).foreach(area => seen = area.getText)
    on(window.portFrom(source))
    waitFor("the words are back, whatever sign they begin with")(seen == "+core\n+ Only the list")
  }

  test("The buttons of the AI settings are there however long the names are") {
    val before = Ai.load(prefs)
    Ai.save(prefs, before ++ (1 to 30).map(number => Ai.Server(s"A server with quite a long name $number", before.head.base, "m")))
    holding = true
    var fits = Vector.empty[Boolean]
    meanwhile = () =>
      val opened = Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getTitle.endsWith("Your own AI") => one }.get
      val inside = nodes(opened.getScene.getRoot)
      opened.setHeight(420)
      opened.getScene.getRoot.applyCss()
      opened.getScene.getRoot.layout()
      Platform.runLater(() => fits = Vector("Save and use", "Test").map(title => inside.collectFirst { case one: Button if one.getText == title => one }
        .exists(one => one.localToScene(one.getBoundsInLocal).getMaxY <= opened.getScene.getHeight)))
    try
      on(all.collectFirst { case one: Button if one.getAccessibleText == "Add or change your own AI" => one }.get.fire())
      waitFor("it was measured")(fits.nonEmpty)
      assertEquals(fits, Vector(true, true))
    finally
      on(Window.getWindows.asScala.collect { case one: Stage if one.getTitle.endsWith("Your own AI") => one }.toVector.foreach(_.hide()))
      Ai.save(prefs, before)
  }

  /** Presses this button as soon as it is there: before anything that ends in the background comes back. */
  private def soon(title: String, tries: Int = 100000): Unit =
    if button(title).exists(one => one.isVisible && !one.isDisabled) then button(title).get.fire()
    else if tries > 0 then Platform.runLater(() => soon(title, tries - 1))

  test("Stop holds also while the shown request is compared with the files") {
    val space = opened("halt") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      (1 to 60).foreach(number => Files.writeString(folder.resolve(s"$number.txt"), "x" * 500000)): Unit
    }
    on(field.setText("Look at it"))
    // Without files that are too many for an AI.
    (9 to 60).foreach(number => Files.move(space.folder.resolve(s"$number.txt"), space.folder.resolve(s".$number")))
    waitFor("the window knows it")(space.files.size == all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Files" => one.getItems.size }.get)
    on(editor.appendText("\n"))
    replies.add("Send this")
    meanwhile = () => Platform.runLater(() => soon("Stop the AI"))
    press("What is sent…")
    waitFor("it has stopped")(says("Stopped. Nothing was saved and nothing was sent."))
    assertEquals(Files.readString(space.folder.resolve("plugin.json")), simple)
    assertEquals(heard.poll(1, TimeUnit.SECONDS), null)
    assert(on(field.getText == "Look at it" && !visible("Stop the AI")))
    on(editor.replaceText(simple))
    on(field.clear())
  }

  test("Other line ends of the edited file end the sending before anything is written") {
    val space = opened("ends") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "one\ntwo\n")
    }
    choose("a.txt")
    on(editor.appendText("three\n"))
    on(field.setText("Look at it"))
    replies.add("Send this")
    meanwhile = () => { Files.writeString(space.folder.resolve("a.txt"), "one\r\ntwo\r\n"); () }
    press("What is sent…")
    waitFor("it is refused")(says("nothing was saved and nothing was sent"))
    // The window looks at the files every few seconds: what it finds does not take the place of that.
    waitFor("both are said")(texts.exists(text => text.contains("nothing was sent") && text.contains("Another program changed a.txt too")))
    on(field.appendText("."))
    Thread.sleep(7000)
    assert(on(texts.exists(_.contains("nothing was sent"))))
    assertEquals(Files.readString(space.folder.resolve("a.txt")), "one\r\ntwo\r\n")
    assertEquals(asked.size, 1, asked.toString)
    assertEquals(on(editor.getText), "one\ntwo\nthree\n")
    on(editor.replaceText("one\ntwo\n"))
    on(field.clear())
  }

  test("A result is not sent when a hidden file changed while it was looked at") {
    val space = opened("secretly") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple.replace("1.0.0", "one"))
      Files.writeString(folder.resolve(".env"), "a")
    }
    press("Check")
    waitFor("it has a problem")(visible("Fix with AI"))
    assert(on(says("The result can repeat what the plugin printed")))
    replies.add("Send this")
    meanwhile = () => { Files.writeString(space.folder.resolve(".env"), "b"); () }
    press("What Fix sends…")
    waitFor("it is refused")(says("nothing was sent"))
    assertEquals(heard.poll(1, TimeUnit.SECONDS), null)
  }

  test("A text that took the place of a picture is shown before it can be deleted") {
    val space = opened("swapped") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.write(folder.resolve("a.png"), Array[Byte](1, -1, 2))
    }
    val path = space.folder.resolve("a.png")
    on(all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Files" => one.asInstanceOf[ListView[String]] }.get.getSelectionModel.select("a.png"))
    waitFor("it is not shown")(editor.getText == "This file is not text.")
    replies.add("Delete")
    on {
      Files.writeString(path, "my notes")
      button("Delete").get.fire()
    }
    waitFor("it is shown")(editor.getText == "my notes")
    assertEquals(asked, Vector.empty)
    assertEquals(Files.readString(path), "my notes")
  }

  test("An answer waits for the person who is looking at another plugin") {
    val first = opened("first") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve("a.txt"), "old\n")
    }
    ask("Change a")
    opened("second")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    answers.put("It is new now.\n" + file("a.txt", "new"))
    waitFor("it is told")(says("Open first to look at the answer"))
    assertEquals(asked, Vector.empty)
    def back() = on {
      val list = all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Your plugins" => one.asInstanceOf[ListView[Path]] }.get
      list.getSelectionModel.select(first.folder)
    }
    back()
    waitFor("it is offered")(visible("Look at the answer") && says("Change a"))
    on0 = first.folder
    replies.add("Save only")
    press("Look at the answer")
    waitFor("it is saved")(Files.readString(first.folder.resolve("a.txt")) == "new\n")
    waitFor("the words are there")(says("It is new now."))
  }

  test("A plugin whose save did not end is not tried before the person has looked at it") {
    val made = Workspace.create(home, "half")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    forge.PluginWriting.default.during[Unit](made.folder, _ => false)(())
    on {
      val list = all.collectFirst { case one: ListView[?] if one.getAccessibleText == "Your plugins" => one.asInstanceOf[ListView[Path]] }.get
      list.getItems.add(made.folder)
      list.getSelectionModel.select(made.folder)
    }
    waitFor("it is said")(says("its files may not fit together"))
    press("Try in aivrelon")
    waitFor("it asks")(asked.size == 1)
    assert(asked.head.contains("Take these files as they are?"), asked.head)
    Thread.sleep(500)
    assert(request("one").isEmpty && Saving.broken(made))
    press("The files are fine as they are")
    waitFor("it is written down")(!Saving.broken(made))
    press("Try in aivrelon")
    waitFor("it is sent")(request("one").nonEmpty)
    press("Stop updating")
  }

  test("A check that waits goes on when the changes cannot be saved any more") {
    assume(python, "Python is not installed")
    val space = opened("stranded") { folder =>
      Files.writeString(folder.resolve("plugin.json"), script)
      Files.writeString(folder.resolve("main.py"), "open('.runs', 'a').write('x')\nimport os, time\nend = time.time() + 60\nwhile not os.path.exists('.go') and time.time() < end: time.sleep(.05)\n")
    }
    def runs = if Files.exists(space.folder.resolve(".runs")) then Files.size(space.folder.resolve(".runs")) else 0L
    replies.add("Start and check")
    press("Check")
    waitFor("the program runs")(runs == 1)
    ask("Write notes")
    replies.add("Save and check")
    answers.put(file("notes.txt", "x"))
    waitFor("another check waits")(Files.exists(space.folder.resolve("notes.txt")))
    // The first check ends while the next question is open, and the answer to that one comes too late.
    ask("Write them again")
    holding = true
    asked = Vector.empty
    answers.put(file("notes.txt", "y"))
    waitFor("the question is open")(asked.nonEmpty)
    assertEquals(runs, 1L)
    Files.writeString(space.folder.resolve(".go"), "")
    waitFor("the first check has ended")(!says("Checking…"))
    assertEquals(runs, 1L)
    Files.writeString(space.folder.resolve("notes.txt"), "theirs")
    holding = false
    on(Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getScene.getRoot.isInstanceOf[DialogPane] => one.getScene.getRoot.asInstanceOf[DialogPane] }
      .foreach(pane => pane.getButtonTypes.asScala.find(_.getText == "Save and check").foreach(pane.lookupButton(_).asInstanceOf[Button].fire())))
    waitFor("the check that waited runs")(runs == 2)
    assertEquals(Files.readString(space.folder.resolve("notes.txt")), "theirs")
    waitFor("it is over")(!says("Checking…"))
    on(field.clear())
  }

  test("A key that others use too is replaced only after a question, and the line at the bottom opens") {
    val url = Ai.load(prefs).head.base
    holding = true
    var inside = Vector.empty[Node]
    var told = ""
    meanwhile = () => if inside.isEmpty then
      inside = nodes(Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getTitle.endsWith("Your own AI") => one }.get.getScene.getRoot)
      inside.collectFirst { case one: ComboBox[?] if one.getAccessibleText == "AI to change" => one.asInstanceOf[ComboBox[String]] }.get.setValue("+ New AI")
      def field(name: String) = inside.collectFirst { case one: TextField if one.getAccessibleText == name => one }.get
      field("Name").setText("Another")
      field("Address").setText(url)
      told = inside.collect { case one: Label => one.getText }.mkString("\n")
      inside.collectFirst { case one: PasswordField => one }.get.setText("sk-1234567890")
      inside.collectFirst { case one: ComboBox[?] if one.getAccessibleText == "Model" => one.asInstanceOf[ComboBox[String]] }.get.getEditor.setText("m")
    try
      on(all.collectFirst { case one: Button if one.getAccessibleText == "Add or change your own AI" => one }.get.fire())
      waitFor("it is filled in")(told.nonEmpty)
      assert(told.contains("Test AI uses the same address"), told)
      replies.add("Cancel")
      asked = Vector.empty
      on(Platform.runLater(() => inside.collectFirst { case one: Button if one.getText == "Save and use" => one }.get.fire()))
      waitFor("it asks")(asked.exists(_.contains("Replace the shared key?")))
      Thread.sleep(300)
      assertEquals(Ai.load(prefs).map(_.name), Vector("Test AI"))
    finally on(Window.getWindows.asScala.collect { case one: Stage if one.getTitle.endsWith("Your own AI") => one }.toVector.foreach(_.hide()))
    holding = false
    asked = Vector.empty
    val status = on(all.collectFirst { case one: Label if one.getAccessibleHelp == "Enter shows the whole text" => one }.get)
    on(Platform.runLater(() => status.fireEvent(javafx.scene.input.KeyEvent(javafx.scene.input.KeyEvent.KEY_PRESSED, "", "", javafx.scene.input.KeyCode.ENTER, false, false, false, false))))
    waitFor("the whole text is shown")(asked.exists(_.contains("What Studio says")))
  }

  test("Mistakes in plugin.json only pause the updates") {
    val space = opened("pause")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    press("Try in aivrelon")
    waitFor("it is sent")(request("one").nonEmpty)
    val first = taken().head
    // Another Studio with the same folder knows that aivrelon may be asking now.
    val other = on(Updates(requests, home.resolve(".tries"), _ => (), () => ()))
    waitFor("the open question is known there")(other.mayAsk(space.folder) && other.elsewhere(space.folder))
    requests.answer(first, TryOutcome.Installed)
    waitFor("the answer is told")(says("aivrelon installed this plugin from your folder"))
    assert(!other.mayAsk(space.folder))
    on(other.close())
    Files.writeString(space.folder.resolve("plugin.json"), "{")
    waitFor("the pause is told")(says("until plugin.json is right again"))
    assert(on(visible("Stop updating")))
    Files.writeString(space.folder.resolve("plugin.json"), simple.replace("1.0.0", "1.1.0"))
    waitFor("the right one is sent")(request("one").nonEmpty)
    // An answer that says why nothing was installed.
    requests.answer(taken().head, TryOutcome.Expired)
    waitFor("it is told")(says("more than ten minutes"))
    press("Stop updating")
  }

  test("A request that came back is not an earlier request too") {
    opened("twice")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    ask("Make it work")
    answers.put("Here.\n" + file("a.txt", "x"))
    waitFor("the words are back")(asked.nonEmpty && field.getText == "Make it work")
    waitFor("it can be sent again")(button("Send").exists(!_.isDisabled))
    val prompt = ask("Make it work")
    assert(!prompt.contains("EARLIER REQUESTS"), prompt.takeRight(400))
    replies.add("Save only")
    answers.put("Here.\n" + file("a.txt", "x"))
    waitFor("it is saved")(asked.size == 2 && !visible("Stop the AI"))
    val next = ask("And now blue")
    assertEquals(next.split("Make it work", -1).length, 2, "one that was done is an earlier request")
    answers.put("Done.")
    waitFor("it is over")(says("Done."))
  }

  test("Mistakes belong to the files that have them") {
    val space = opened("right")(folder => { Files.writeString(folder.resolve("plugin.json"), simple); () })
    // It was wrong when the person pressed Try and is right by now.
    on(window.showMistakes(space))
    waitFor("the change is told")(says("it was changed at that moment"))
    assert(!on(visible("Fix with AI")))
  }

  test("Pack asks once, however often it is pressed") {
    opened("packed") { folder =>
      Files.writeString(folder.resolve("plugin.json"), simple)
      Files.writeString(folder.resolve(".config"), "x"); ()
    }
    on { val pack = button("Pack…").get; pack.fire(); pack.fire(); pack.fire() }
    waitFor("it asks")(asked.nonEmpty)
    Thread.sleep(700)
    assertEquals(asked.count(_.contains("Pack without these files?")), 1, asked)
  }

  test("The settings of an AI that another Studio changed meanwhile are not undone") {
    val before = Ai.load(prefs)
    val url = before.head.base
    holding = true
    var inside = Vector.empty[Node]
    meanwhile = () => if inside.isEmpty then
      inside = nodes(Window.getWindows.asScala.collectFirst { case one: Stage if one.isShowing && one.getTitle.endsWith("Your own AI") => one }.get.getScene.getRoot)
    def model = inside.collectFirst { case one: ComboBox[?] if one.getAccessibleText == "Model" => one.asInstanceOf[ComboBox[String]] }.get.getEditor
    def said(part: String) = inside.exists { case one: Label => one.getText.contains(part); case _ => false }
    def save() = on(Platform.runLater(() => inside.collectFirst { case one: Button if one.getText == "Save and use" => one }.get.fire()))
    try
      on(all.collectFirst { case one: Button if one.getAccessibleText == "Add or change your own AI" => one }.get.fire())
      waitFor("it is open")(inside.nonEmpty)
      val newer = Ai.Server("Test AI", "http://127.0.0.1:9/v1", "m")
      Ai.save(prefs, Vector(newer))
      on(model.setText("mine"))
      save()
      waitFor("the change is told")(said("has changed Test AI meanwhile"))
      assertEquals(Ai.load(prefs), Vector(newer))
      assertEquals(on(model.getText), "mine")
      // Now the person knows it.
      save()
      waitFor("it is saved")(Ai.load(prefs) == Vector(Ai.Server("Test AI", url, "mine")))
    finally
      on(Window.getWindows.asScala.collect { case one: Stage if one.getTitle.endsWith("Your own AI") => one }.toVector.foreach(_.hide()))
      Ai.save(prefs, before)
  }

  test("An idea is kept when Studio closes before its answer was looked at") {
    val place = Files.createDirectories(temp.resolve("second"))
    var other: StudioWindow = null
    var shown: Stage = null
    on {
      shown = Stage()
      shown.setOpacity(0)
      holding = true
      other = StudioWindow(shown, place, requests, prefs, (_, _) => ())
      other.show()
    }
    def idea = nodes(shown.getScene.getRoot).collectFirst { case one: TextArea if one.getAccessibleText == "Your idea" => one }.get
    on {
      idea.setText("A clock")
      nodes(shown.getScene.getRoot).collectFirst { case one: Button if one.getText == "Create with AI" => one }.get.fire()
    }
    assert(heard.poll(30, TimeUnit.SECONDS).contains("A clock"))
    on {
      idea.setText("A calendar")
      other.close()
      shown.hide()
    }
    answers.put("")
    assertEquals(Drafts(place.resolve(".drafts")).read("idea"), "A clock\n\nA calendar")
  }
