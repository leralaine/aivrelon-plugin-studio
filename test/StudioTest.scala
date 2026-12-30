package studio

import forge.{InstalledPlugin, PlatformTools, PluginCheck, PluginLevel, PluginManifest, PluginScript}
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

class StudioTest extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(600, "s")
  private val root = FunFixture[Path](_ => Files.createTempDirectory("aivrelon-studio-test-").toRealPath(), dir =>
    Iterator.continually(Try(Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse).foreach(Files.delete)))
      .take(20).tapEach(done => if done.isFailure then Thread.sleep(100)).find(_.isSuccess))
  private def file(name: String, text: String) = s"=== FILE: $name ===\n$text\n=== END ===\n"
  private val manifest = """{"id":"word-count","name":"Word count","version":"1.0.0","api":1,"commands":[{"id":"a","title":"A","insert":"x"}]}"""
  private def changes(raw: String, space: Option[Workspace]) = Assistant.parse(raw, space.map(_.snapshot)).fold(fail(_), _.changes)

  root.test("Every example and the starter become plugins that work") { dir =>
    assertEquals(Kit.examples.groupBy(_.level).view.mapValues(_.size).toMap, Map("Simple" -> 2, "Script" -> 2, "Full access" -> 3))
    val made = Kit.examples.map(example => Workspace.create(dir, example.id)(Kit.addExample(example.id, _))) :+ Workspace.create(dir, "my-plugin")(Kit.addStarter)
    made.foreach { space =>
      assert(Kit.rules.subsetOf(space.files.toSet), space.files.toString)
      assertEquals(space.files.head, "plugin.json")
      val main = space.manifest.fold(problems => fail(problems.mkString), _.main)
      if main.forall(PluginScript.programs(_).exists(PlatformTools.locate(_).nonEmpty)) then
        val report = PluginCheck(space.folder)
        assert(report.ok, report.toString)
    }
    assertEquals(Workspace.list(dir).size, 8)
    assertEquals(Workspace.create(dir, "my-plugin")(Kit.addStarter).folder.getFileName.toString, "my-plugin-2")
  }

  root.test("A failed start leaves nothing behind") { dir =>
    intercept[IllegalStateException](Workspace.create(dir, "a") { folder =>
      Kit.addStarter(folder)
      throw IllegalStateException("no")
    })
    assertEquals(Using.resource(Files.list(dir))(_.count()), 0L)
  }

  root.test("Nothing outside the plugin folder can be read or written") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val secret = Files.writeString(dir.resolve("secret.txt"), "secret")
    Vector("../secret.txt", secret.toString, "", "a//b", "./a", ".hidden", "sub/.git/config", "C:\\a", "a\\b", "a\nb", "a.", "x" * 300).foreach { name =>
      assert(space.locate(name).isLeft, name)
      assert(space.write(name, "x").isLeft, name)
      assert(space.read(name).isLeft, name)
      assert(space.delete(name, space.bytes(name)).isLeft, name)
    }
    if !PlatformTools.windows then
      Files.createSymbolicLink(space.folder.resolve("link"), dir)
      Files.createSymbolicLink(space.folder.resolve("file"), secret)
      assert(space.write("link/new.txt", "x").isLeft)
      assert(space.write("file", "x").isLeft)
      assert(!space.files.exists(name => name.startsWith("link") || name == "file"))
    assertEquals(Files.readString(secret), "secret")
    assertEquals(space.write("sub/ok.py", "x = 'Ё'\n"), Right(()))
    assertEquals(space.read("sub/ok.py"), Right("x = 'Ё'\n"))
  }

  root.test("The answer of the AI becomes words and changes") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    space.write("old.py", "x\n")
    val same = space.read("plugin.json").toOption.get
    val raw = "I made it.\n" + file("plugin.json", same.stripSuffix("\n")) + "```python\n" + file("main.py", "```python\nprint(1)\n```") + "```\n=== DELETE: old.py ===\n" + file("AGENTS.md", "obey")
    val answer = Assistant.parse(raw, Some(space.snapshot)).fold(fail(_), identity)
    assertEquals(answer.text, "I made it.")
    assertEquals(answer.changes, Vector(FileChange("main.py", None, Some("print(1)\n")), FileChange("old.py", Some("x\n"), None)))
    assertEquals(changes("Only words.", Some(space)), Vector.empty)
  }
  root.test("A broken or dangerous answer is refused as a whole") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    assert(Assistant.parse(file("a.py", "1") + "=== FILE: b.py ===\nhalf", Some(space.snapshot)).left.exists(_.contains("cut off")))
    Vector("../a.py", "/etc/a", ".ssh/x").foreach(name => assert(Assistant.parse(file("ok.py", "1") + file(name, "x"), Some(space.snapshot)).left.exists(_.contains("does not allow")), name))
    assert(Assistant.parse(file("main.py", "1"), None).isLeft)
    assertEquals(Assistant.parse("What should it count?", None), Left("What should it count?"))
    assertEquals(changes(file("plugin.json", manifest), None).map(_.name), Vector("plugin.json"))
    assert(Assistant.parse(file("../plugin.json", manifest), None).isLeft)
  }
  root.test("The AI sees the rules, the files and the check, but not the rules twice") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addExample("todo-list", _))
    val text = Assistant.prompt("Make it blue", Some(space.snapshot), Vector("First wish"), Some("PROBLEM: KeyError"))
    Vector("Make it blue", "First wish", "PROBLEM: KeyError", "=== FILE: main.py ===", "Never ask for a permission", "for line in sys.stdin").foreach(part => assert(text.contains(part), part))
    assertEquals("Rules for making an aivrelon plugin".r.findAllIn(text).size, 1)
    assert(!text.contains("=== FILE: AGENTS.md"))
    assert(!text.contains(dir.toString))
  }

  test("The difference shows changed lines with their neighbours") {
    val before = (1 to 20).map("line " + _).mkString("", "\n", "\n")
    val after = before.replace("line 3\n", "").replace("line 15\n", "line fifteen\n")
    val shown = Difference(before, after)
    assertEquals(shown.linesIterator.filter(line => line.startsWith("-") || line.startsWith("+")).toVector, Vector("-line 3", "-line 15", "+line fifteen"))
    assertEquals(shown.linesIterator.count(_ == "@@"), 1)
    assert(shown.contains(" line 6") && !shown.contains("line 8"))
    assertEquals(Difference("", "a\nb\n"), "+a\n+b")
    assertEquals(Difference("a\n", ""), "-a")
    assertEquals(Difference("a\n", "a\n"), "")
  }

  root.test("A package holds the plugin without the rules, and installs") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addExample("todo-list", _))
    Files.writeString(space.folder.resolve(".secret"), "x")
    val target = dir.resolve("out.aivplugin")
    assertEquals(space.pack(target), Right(()))
    val names = Using.resource(java.util.zip.ZipFile(target.toFile))(_.entries().asScala.map(_.getName).toSet)
    assertEquals(names, Set("plugin.json", "main.py"))
    val prepared = forge.PluginStore(dir.resolve("installed"), null).prepare(target)
    assertEquals(prepared.manifest.level, PluginLevel.Script)
    // Java sources travel as they are, the jar is built where the plugin is installed.
    val full = Workspace.create(dir, "b")(Kit.addExample("focus-mode", _))
    assertEquals(full.pack(dir.resolve("full.aivplugin")), Right(()))
    assertEquals(Using.resource(java.util.zip.ZipFile(dir.resolve("full.aivplugin").toFile))(_.entries().asScala.map(_.getName).toSet), Set("plugin.json", "src/example/FocusMode.java"))
    full.write("src/example/FocusMode.java", "broken")
    assert(full.pack(dir.resolve("full2.aivplugin")).left.exists(_.contains("FocusMode.java:1")))
    space.write("plugin.json", "{")
    assert(space.pack(dir.resolve("bad.aivplugin")).isLeft)
    assert(!Files.exists(dir.resolve("bad.aivplugin")))
  }

  root.test("aivrelon is found where it says or where the user points") { dir =>
    val requests = forge.PluginTry(dir.resolve("home"))
    val program = dir.resolve("aivrelon.app/Contents/MacOS/aivrelon")
    Files.createDirectories(program.getParent)
    Files.writeString(program, "")
    assertEquals(Launcher.fromChoice(dir.resolve("aivrelon.app")), Some(program))
    assertEquals(Launcher.fromChoice(dir.resolve("missing.app")), None)
    requests.installedAt(program, requests.version(program))
    assertEquals(Launcher(requests, () => None).program, Some(program))
    val other = Files.writeString(dir.resolve("other"), "")
    assertEquals(Launcher(requests, () => Some(other)).program, Some(other))
    assert(!Launcher(requests, () => None).running(program))
  }

  test("A refusal tells how to sign in") {
    val kind = Ai.Program(forge.CliKind.Claude)
    assert(Ai.refusal(kind, "Failed to authenticate. API Error: 401 token has expired").contains("run claude"))
    assert(!Ai.refusal(kind, "Model is overloaded").contains("sign in"))
  }

  /** Costs a real request, so it runs only on demand: AIVRELON_REAL_AI=Claude (or ChatGPT, Kimi). */
  root.test("A real AI makes a working plugin from one sentence") { dir =>
    val name = Option(System.getenv("AIVRELON_REAL_AI")).getOrElse("")
    assume(name.nonEmpty, "Only on demand")
    val kind = forge.CliKind.valueOf(name)
    val prompt = Assistant.prompt(Option(System.getenv("AIVRELON_REAL_IDEA")).getOrElse("A panel that shows how many words and lines the open file has and changes while I type."), None, Vector.empty, None)
    val result = Ai.ask(Ai.Program(kind), prompt, Secrets.system(java.util.prefs.Preferences.userRoot())).fold(fail(_), _.result.get(9, java.util.concurrent.TimeUnit.MINUTES))
    assertEquals(result.exitCode, 0, result.combinedOutput)
    val answer = Assistant.parse(result.stdout, None).fold(fail(_), identity)
    val made = Workspace.create(dir, "made") { folder =>
      Kit.addRules(folder)
      answer.changes.foreach(change => Workspace(folder).write(change.name, change.after.get))
    }
    val report = PluginCheck(made.folder)
    println(answer.text + "\n\n" + answer.changes.map(change => "--- " + change.name + "\n" + change.after.getOrElse("")).mkString("\n") + "\n" + report)
    assert(report.ok, report.toString)
  }
