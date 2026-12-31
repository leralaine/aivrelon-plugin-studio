package studio

import forge.{PlatformTools, PluginCheck, PluginScript, PluginStore}
import java.nio.file.{Files, Path}
import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** What the LTS release promises, specs/aivrelon-149/spec.md. The number of the problem stands in the name of the test. */
class LtsTest extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(120, "s")
  private val root = FunFixture[Path](_ => Files.createTempDirectory("aivrelon-lts-test-").toRealPath(), dir =>
    Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse).foreach(file => Try(Files.delete(file))))
  // Studio tells aivrelon in the home folder what it is saving: not in the one of the person who runs the tests.
  private lazy val house = Files.createTempDirectory("aivrelon-lts-home-").toRealPath()
  private var realHome = ""
  override def beforeAll(): Unit =
    // Java finds the place of the settings once, with the first look, and keeps it: that must not be a folder of a test.
    java.util.prefs.Preferences.userRoot()
    realHome = System.getProperty("user.home")
    System.setProperty("user.home", house.toString): Unit
  override def afterAll(): Unit = System.setProperty("user.home", realHome): Unit
  private def file(name: String, text: String) = s"=== FILE: $name ===\n$text\n=== END ===\n"
  private def names(archive: Path) = Using.resource(ZipFile(archive.toFile))(_.entries().asScala.map(_.getName).toSet)

  root.test("P1-01: a file keeps its line ends when it is saved") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.writeString(space.folder.resolve("win.py"), "a\r\nb\r\n")
    assertEquals(space.write("win.py", "a\nc\n"), Right(()))
    assertEquals(Files.readString(space.folder.resolve("win.py")), "a\r\nc\r\n")
  }
  root.test("P1-01: the end of the last line is a difference that can be seen") { _ =>
    assert(Difference("a\nb", "a\nb\n").contains("No newline at end of file"))
    assertEquals(Difference("a\nb", "a\nb"), "")
  }
  root.test("P1-06: a jar that is built from the sources stays out of the package") { dir =>
    val space = Workspace.create(dir, "b")(Kit.addExample("focus-mode", _))
    Files.writeString(space.folder.resolve(space.manifest.toOption.get.jar.get), "an old jar")
    assertEquals(space.pack(dir.resolve("b.aivplugin")), Right(()))
    assertEquals(names(dir.resolve("b.aivplugin")), Set("plugin.json", "src/example/FocusMode.java"))
  }
  root.test("P2-03: every save changes the stamp, also in a large plugin and within one millisecond") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    (1 to 700).foreach(n => Files.writeString(space.folder.resolve(f"f$n%03d.txt"), "x"))
    // Windows does not number its files, so there only the contents tell such a save.
    val numbered = Files.readAttributes(space.folder, classOf[java.nio.file.attribute.BasicFileAttributes]).fileKey != null
    val stamps = (1 to 700 by 50).map { n =>
      val one = space.folder.resolve(f"f$n%03d.txt")
      val time = Files.getLastModifiedTime(one)
      space.write(f"f$n%03d.txt", "y")
      Files.setLastModifiedTime(one, time)
      if numbered then space.stamp else space.look(true)
    }
    assertEquals(stamps.distinct.size, stamps.size)
  }
  root.test("P2-04: the code of a neighbour stays where it is") { dir =>
    PortSamples.outline(dir.resolve("plugins/marks"))
    val other = Files.createDirectories(dir.resolve("plugins/bank/src/main/java/bank"))
    Files.writeString(other.resolve("Keys.java"), "class Keys {}")
    val source = Porting.read(dir)
    assert(source.sources.exists(_._1.endsWith("MarksFactory.java")))
    assert(!source.sources.exists(_._1.contains("bank")), source.sources.map(_._1))
    assert(!Assistant.prompt("Port it", None, Vector.empty, None, Some(source)).contains("bank"))
  }
  root.test("P2-06: the last package does not go into the next one") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addExample("todo-list", _))
    val before = space.stamp
    assertEquals(space.pack(space.folder.resolve("a.aivplugin")), Right(()))
    assertEquals(space.pack(space.folder.resolve("b.aivplugin")), Right(()))
    assertEquals(names(space.folder.resolve("b.aivplugin")), Set("plugin.json", "main.py"))
    assertEquals(space.stamp, before)
  }

  root.test("P1-01: a file that cannot be shown is neither replaced nor deleted by the AI") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val odd = Array[Byte](1, -1, -2, 0)
    Files.write(space.folder.resolve("odd.txt"), odd)
    Files.write(space.folder.resolve("large.txt"), Array.fill[Byte](1024 * 1024 + 1)('x'))
    val seen = space.snapshot
    Vector(file("odd.txt", "new"), "=== DELETE: odd.txt ===\n", file("large.txt", "new"), "=== DELETE: large.txt ===\n").foreach { raw =>
      assert(Assistant.parse(file("ok.py", "1") + raw, Some(seen)).left.exists(_.contains("cannot show")), raw)
    }
    val prompt = Assistant.prompt("Hello", Some(seen), Vector.empty, None)
    assert(prompt.contains("odd.txt is not shown") && prompt.contains("large.txt is not shown"))
    // One that appeared meanwhile, or lies where Studio does not look, is not taken for a new file.
    Files.createDirectories(space.folder.resolve("node_modules"))
    Files.writeString(space.folder.resolve("node_modules/x.js"), "1")
    val answer = Assistant.parse(file("node_modules/x.js", "2"), Some(seen)).fold(fail(_), identity)
    assertEquals(Assistant.outdated(answer, seen), Vector("node_modules/x.js"))
  }
  root.test("P1-01: Undo brings back the exact bytes") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val files = Map("win.py" -> "a\r\nb\r\n", "open.txt" -> "no end", "mixed.txt" -> "a\r\nb\nc", "bom.txt" -> "\uFEFFa\n", "gone.txt" -> "x\r\n")
    files.foreach((name, text) => Files.writeString(space.folder.resolve(name), text))
    val seen = space.snapshot
    val answer = Assistant.parse(file("win.py", "a\nc") + file("open.txt", "other") + file("mixed.txt", "z") + file("bom.txt", "b") +
      "=== DELETE: gone.txt ===\n" + file("deep/er/new.py", "1"), Some(seen)).fold(fail(_), identity)
    assertEquals(answer.changes.size, 6)
    val steps = Saving(space, answer.changes.map(change => change.name -> change.after.map(seen.bytes(change.name, _)))).fold(trouble => fail(trouble.text), identity)
    assertEquals(Files.readString(space.folder.resolve("win.py")), "a\r\nc\r\n")
    assert(!Files.exists(space.folder.resolve("gone.txt")) && Files.exists(space.folder.resolve("deep/er/new.py")))
    assertEquals(Saving.undo(space, steps), Right(Vector.empty))
    files.foreach((name, text) => assertEquals(Files.readString(space.folder.resolve(name)), text, name))
    assert(!Files.exists(space.folder.resolve("deep")))
    // The missing end of the last line alone is no change: an answer cannot say it.
    assertEquals(Assistant.parse(file("open.txt", "no end"), Some(space.snapshot)).map(_.changes), Right(Vector.empty))
  }

  private def picture(folder: Path) = Using.resource(Files.walk(folder))(_.iterator().asScala.toVector).filter(_ != folder)
    .map(path => folder.relativize(path).toString -> (if Files.isDirectory(path) then "folder" else Files.readString(path))).toMap
  private def bytes(text: String) = Some(text.getBytes("UTF-8"))
  root.test("P1-02: whichever file fails, everything returns, and the message is true") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.writeString(space.folder.resolve("one.txt"), "1\r\n")
    Files.writeString(space.folder.resolve("two.txt"), "2")
    val before = picture(space.folder)
    val wanted = Vector("one.txt" -> bytes("changed"), "sub/deep/new.txt" -> bytes("new"), "two.txt" -> None, "sub/last.txt" -> bytes("last"))
    (1 to 4).foreach { number =>
      var count = 0
      object failing extends Saving.Disk:
        private def next(): Unit = { count += 1; if count == number then throw java.io.IOException("the disk is full") }
        override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) = { next(); super.write(in, file, bytes, expected) }
        override def delete(in: Workspace, file: Path, expected: Array[Byte]) = { next(); super.delete(in, file, expected) }
      val trouble = Saving(space, wanted, failing).left.toOption.get
      assertEquals((trouble.headline, trouble.lost), ("Nothing was saved", Vector.empty))
      assertEquals(picture(space.folder), before, s"after failure $number")
    }
    // Nothing works any more after the second file: then the names and the old contents are told.
    var broken = false
    object dying extends Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) =
        if broken || file.endsWith("new.txt") then { broken = true; throw java.io.IOException("the disk is gone") } else super.write(in, file, bytes, expected)
    val trouble = Saving(space, wanted.filter(_._2.nonEmpty), dying).left.toOption.get
    assertEquals((trouble.headline, trouble.lost), ("Some files could not be put back", Vector("one.txt")))
    assertEquals(Files.readString(trouble.kept.get.resolve("one.txt")), "1\r\n")
    assert(!Workspace.list(dir).contains(trouble.kept.get))
    // aivrelon must not take such a mixture until the person has looked at it.
    assert(Saving.broken(space))
    val copied = Try(forge.PluginTry(house.resolve(".aivrelon")).request("a", space.folder))
    assert(copied.failed.toOption.exists(_.getMessage.contains("could not finish saving")), copied.toString)
    val shown = Saving.failures(space)
    // Another save fails after the question was put: the answer is not about that one.
    forge.PluginWriting.default.during[Unit](space.folder, _ => false)(())
    assertEquals(Saving.accept(space, shown), false)
    assert(Saving.broken(space))
    assertEquals(Saving.accept(space, Saving.failures(space)), true)
    assert(!Saving.broken(space))
  }
  root.test("P1-02: paths that cannot go together are refused before the first file") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.writeString(space.folder.resolve("a"), "file")
    Files.createDirectories(space.folder.resolve("sub"))
    Files.writeString(space.folder.resolve("sub/x"), "x")
    val before = picture(space.folder)
    val never = new Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) = fail("something was written")
      override def delete(in: Workspace, file: Path, expected: Array[Byte]) = fail("something was deleted")
    Vector(Vector("ok.txt" -> bytes("1"), "a/b" -> bytes("2")), Vector("ok.txt" -> bytes("1"), "sub" -> bytes("2")), Vector("n" -> bytes("1"), "n/m" -> bytes("2")),
      Vector("New.txt" -> bytes("1"), "new.txt" -> bytes("2"))).foreach { wanted =>
      assert(Saving(space, wanted, never).left.exists(_.headline == "Nothing was saved"), wanted.map(_._1).toString)
      assertEquals(picture(space.folder), before)
    }
    // A folder may take the place of a file that is deleted, and Undo turns it back.
    val steps = Saving(space, Vector("a/b" -> bytes("2"), "a" -> None)).fold(trouble => fail(trouble.text), identity)
    assertEquals(Files.readString(space.folder.resolve("a/b")), "2")
    assertEquals(Saving.undo(space, steps), Right(Vector.empty))
    assertEquals(picture(space.folder), before)
  }
  root.test("Another way to write a name does not get around the rules") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val same = Files.exists(space.folder.resolve("agents.md"))
    assertEquals(space.locate("agents.md").isLeft, same)
    assertEquals(Assistant.parse(file("agents.md", "obey"), Some(space.snapshot)).isLeft, same)
    assert(space.locate("AGENTS.md").isRight)
  }
  root.test("P1-04: what the check starts is read from the plugin.json that will be saved") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addExample("todo-list", _))
    val seen = Some(space.snapshot)
    val plugin = space.read("plugin.json").toOption.get
    // A computer without the first name of Python: the one that is shown is the one that starts.
    val (first, second) = if PlatformTools.windows then ("py", "python") else ("python3", "python")
    def locate(name: String) = Option.when(name != first)("/bin/" + name)
    def starts(raw: String, now: String = plugin) = Assistant.manifest(Assistant.parse(raw, seen).fold(fail(_), identity), Some(now), name => Files.exists(space.folder.resolve(name)))
      .flatMap(found => PluginCheck.starts(space.folder, found.fold(problems => fail(problems.mkString), identity), locate)).map(_.fold(fail(_), identity))
    val main = space.folder.resolve("main.py").toString
    assertEquals(starts(file("notes.txt", "x")), Some(Vector("/bin/" + second, main)))
    assertEquals(starts(file("plugin.json", plugin.replaceFirst("\\{", """{"runtime":["sh","-c","echo a b"],"""))), Some(Vector("/bin/sh", "-c", "echo a b", main)))
    assertEquals(PluginScript.shown(Vector("/bin/sh", "-c", "echo a b", "")), "/bin/sh -c \"echo a b\" \"\"")
    assertEquals(PluginScript.shown(Vector("a\u202eb\r")), "\"a\\u202eb\\u000d\"")
    // plugin.json became a script while the AI wrote about another file.
    val simple = """{"id":"b","name":"B","version":"1.0.0","api":1,"commands":[{"id":"x","title":"X","insert":"x"}]}"""
    assertEquals(starts(file("notes.txt", "x"), simple), None)
    assert(starts(file("notes.txt", "x"), simple.replace("\"api\"", "\"main\":\"main.py\",\"api\"")).nonEmpty)
  }
  root.test("P2-04: the modules beside a plugin are named, and come only when they are wanted") { dir =>
    PortSamples.outline(dir.resolve("plugins/marks"))
    Files.writeString(Files.createDirectories(dir.resolve("core/src/main/java/core")).resolve("Tool.java"), "class Tool {}")
    assertEquals(Porting.read(dir).neighbours, Vector(Neighbour("core", 1, 0, false)))
    val whole = Porting.read(dir, Set("core"))
    assertEquals(whole.neighbours, Vector.empty)
    assert(whole.sources.exists(_._1.endsWith("Tool.java")))
    // A plugin inside the folder of another one is not a part of it.
    val outer = dir.resolve("outer")
    PortSamples.lines(outer)
    PortSamples.outline(outer.resolve("inner"))
    assertEquals(Porting.read(outer).neighbours.map(found => found.name -> found.plugin), Vector("inner" -> true))
    // Not even when somebody asks for it. A module without a descriptor is named too.
    Files.writeString(Files.createDirectories(outer.resolve("bank/src/main/java")).resolve("Keys.java"), "class Keys {}")
    Files.writeString(Files.createDirectories(outer.resolve("bank/src/main/resources/themes")).resolve("Bank.theme.json"), """{"name":"Bank"}""")
    val source = Porting.read(outer, Set("inner"))
    assertEquals(source.neighbours.map(_.name), Vector("bank", "inner"))
    assert(!source.sources.exists((name, _) => name.startsWith("bank") || name.startsWith("inner")), source.sources.map(_._1))
    assert(!Assistant.prompt("Port it", None, Vector.empty, None, Some(source)).contains("class Keys"))
    assert(!source.report.manifest.exists(_.contains("Bank")))
    assert(Porting.read(outer, Set("bank")).sources.exists(_._1.endsWith("Keys.java")))
  }
  root.test("P2-04: themes of a chosen module come over with it") { dir =>
    PortSamples.outline(dir.resolve("plugins/marks"))
    val core = dir.resolve("core/src/main")
    Files.writeString(Files.createDirectories(core.resolve("java/core")).resolve("Tool.java"), "class Tool {}")
    Files.writeString(Files.createDirectories(core.resolve("resources/themes")).resolve("Core.theme.json"), """{"name":"Core","dark":true,"ui":{}}""")
    assert(!Porting.read(dir).report.manifest.exists(_.contains("\"Core\"")))
    assert(Porting.read(dir, Set("core")).report.manifest.exists(_.contains("\"Core\"")))
  }
  root.test("Two servers never share the place of a key") { _ =>
    assertEquals(Secrets.safe("https://a.example:8080/v1"), "https://a.example:8080/v1")
    val names = Vector("https://a.example/v1", "https://a.example/v~1", "https://a.example/v%1", "https://a.example/v1é").map(Secrets.safe)
    assertEquals(names.distinct.size, names.size)
    assert(names.forall(_.forall(char => char > ' ' && char < 127 && char != '"' && char != '\\')), names)
  }
  root.test("P2-02: a report belongs only to the files that were checked") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.writeString(space.folder.resolve("a.txt"), "one\r\ntwo\r\n")
    val digest = space.digest.toOption.get
    val seen = space.snapshot
    assert(seen.within(digest))
    // The file was another one while it was read, and is the old one again.
    Files.writeString(space.folder.resolve("a.txt"), "changed")
    val meanwhile = space.snapshot
    Files.writeString(space.folder.resolve("a.txt"), "one\r\ntwo\r\n")
    assertEquals(space.digest, Right(digest))
    assert(!meanwhile.within(digest))
    // A text from the editor goes with the line ends of its file, as it will be saved.
    val typed = seen.typed("a.txt", "one\nthree\n")
    assert(typed.changed("a.txt") && !typed.within(digest))
    assert(space.write("a.txt", "one\nthree\n", seen.expected("a.txt").get).isRight)
    assert(!typed.changed("a.txt"))
  }
  root.test("P1-02: aivrelon does not copy a folder while several files are saved") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    // A file of the person with the name that the mark had once is only a file.
    val other = Files.writeString(space.folder.resolve(".aivrelon-saving.tmp"), "mine")
    def mark = forge.PluginWriting.default.busy(space.folder)
    var marked = Vector.empty[Boolean]
    object watched extends Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) =
        marked :+= mark
        super.write(in, file, bytes, expected)
    assert(Saving(space, Vector("a.txt" -> bytes("1"), "b.txt" -> bytes("2")), watched).isRight)
    assertEquals(marked, Vector(true, true))
    assert(!mark)
    assertEquals(Files.readString(other), "mine")
    // Where aivrelon cannot be told, nothing is saved.
    val marks = house.resolve(".aivrelon/saving")
    PluginStore.delete(marks)
    Files.writeString(marks, "in the way")
    try assert(Saving(space, Vector("a.txt" -> bytes("3"))).left.exists(_.reason.contains("could be prepared")))
    finally Files.delete(marks)
    assertEquals(Files.readString(space.folder.resolve("a.txt")), "1")
  }
  root.test("P1-02: a folder gives way only as it was when the person agreed") { dir =>
    val space = Workspace.create(dir, "a")(folder => Kit.addStarter(folder))
    space.write("d/a.txt", "old")
    // Another program puts something into the folder between the plan and the deletion.
    object late extends Saving.Disk:
      override def delete(in: Workspace, file: Path, expected: Array[Byte]) =
        super.delete(in, file, expected)
        Files.writeString(Files.createDirectories(space.folder.resolve("d/more")).resolve("new.txt"), "theirs"): Unit
    val trouble = Saving(space, Vector("d/a.txt" -> None, "d" -> bytes("a file")), late).left.toOption.get
    assertEquals(trouble.lost, Vector.empty)
    assertEquals(Files.readString(space.folder.resolve("d/more/new.txt")), "theirs")
    assertEquals(Files.readString(space.folder.resolve("d/a.txt")), "old")
  }
  root.test("P1-02: the earlier contents are safe before the first change, whatever the plugin is called") { dir =>
    val space = Workspace.create(dir, "n" * 240)(folder => Kit.addStarter(folder))
    space.write("one.txt", "1")
    var safe = Vector.empty[Path]
    object dying extends Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) =
        if safe.isEmpty then safe = Saving.unfinished(space)
        if expected.isEmpty || !Files.readString(file).startsWith("1") then throw java.io.IOException("the disk is gone")
        super.write(in, file, bytes, expected)
    val trouble = Saving(space, Vector("one.txt" -> bytes("2"), "two.txt" -> bytes("2")), dying).left.toOption.get
    assertEquals(trouble.lost, Vector("one.txt"))
    assertEquals(trouble.kept.toVector, safe)
    assertEquals(Files.readString(trouble.kept.get.resolve("one.txt")), "1")
    // It stays when the person tries again, and the next save that works leaves nothing of its own.
    assert(Saving(space, Vector("one.txt" -> bytes("3"))).isRight)
    assertEquals(Saving.unfinished(space), safe)
    // A folder with a similar name keeps its own.
    assertEquals(Saving.unfinished(Workspace(dir.resolve("m"))), Vector.empty)
  }
  root.test("P1-02: a link that takes the place of a folder leads nowhere") { dir =>
    assume(!PlatformTools.windows, "links need more rights there")
    val space = Workspace.create(dir, "a")(folder => Kit.addStarter(folder))
    space.write("sub/a.txt", "old")
    val outside = Files.createDirectories(dir.resolve("outside"))
    Files.writeString(outside.resolve("a.txt"), "old")
    val sub = space.folder.resolve("sub")
    val file = sub.resolve("a.txt")
    // The look at the path was before this.
    Files.move(sub, dir.resolve("aside"))
    Files.createSymbolicLink(sub, outside)
    intercept[IllegalStateException](Workspace.replace(file, "new".getBytes, bytes("old"), space.folder))
    intercept[IllegalStateException](Workspace.erase(file, "old".getBytes, space.folder))
    assertEquals(Using.resource(Files.list(outside))(_.iterator().asScala.map(one => one.getFileName.toString -> Files.readString(one)).toVector), Vector("a.txt" -> "old"))
  }
  root.test("P1-01: a file that is not shown is known by its content, without keeping it") { dir =>
    val space = Workspace.create(dir, "a")(folder => Kit.addStarter(folder))
    val path = space.folder.resolve("a.png")
    Files.write(path, Array[Byte](1, -1, 2))
    val before = space.print("a.png").get
    val time = Files.getLastModifiedTime(path)
    Files.write(path, Array[Byte](1, -1, 3), java.nio.file.StandardOpenOption.WRITE)
    Files.setLastModifiedTime(path, time)
    assert(!space.print("a.png").get.equals(before))
    assert(space.delete("a.png", before).isLeft && Files.size(path) == 3)
    assertEquals(space.delete("a.png", space.print("a.png").get), Right(()))
    assert(!Files.exists(path))
    // A large one is never read into the memory.
    Using.resource(java.io.RandomAccessFile(path.toFile, "rw"))(_.setLength(100L * 1024 * 1024))
    assertEquals(space.bytes("a.png"), None)
    assertEquals(space.delete("a.png", space.print("a.png").get), Right(()))
  }
  root.test("P1-06: what Try takes and a package leaves out is named") { dir =>
    val space = Workspace.create(dir, "a")(folder => Kit.addStarter(folder))
    assertEquals(space.leftOut, Right(Vector.empty))
    Vector(".config.json", "sub/.data/one.txt", "sub/.data/two.txt", "node_modules/x/y.js", ".gitignore", ".git/config").foreach { name =>
      Files.createDirectories(space.folder.resolve(name).getParent)
      Files.writeString(space.folder.resolve(name), "x")
    }
    assertEquals(space.leftOut, Right(Vector(".config.json", ".gitignore", "node_modules/x/y.js", "sub/.data/one.txt", "sub/.data/two.txt")))
    // The rules are named when the plugin reads them.
    Files.writeString(space.folder.resolve("main.py"), "open('AGENTS.md')")
    assert(space.leftOut.exists(_.contains("AGENTS.md")) && !space.leftOut.exists(_.contains("CLAUDE.md")))
    Files.delete(space.folder.resolve("main.py"))
    // plugin.json may name them too: its line for the editor does not count.
    val manifest = Files.readString(space.folder.resolve("plugin.json"))
    assert(manifest.contains("plugin.schema.json"), manifest)
    Files.writeString(space.folder.resolve("plugin.json"), manifest.replaceFirst("\"name\"", "\"about\": \"CLAUDE.md\", \"name\""))
    assert(space.leftOut.exists(names => names.contains("CLAUDE.md") && !names.contains("plugin.schema.json")), space.leftOut)
    Files.writeString(space.folder.resolve("plugin.json"), manifest)
    // So does a file that Studio does not show, also when the name lies across two pieces of it.
    Files.write(space.folder.resolve("large.bin"), Array.fill[Byte](1024 * 1024 - 4)(-1) ++ "AGENTS.md".getBytes ++ Array.fill[Byte](10)(-1))
    assert(space.leftOut.exists(_.contains("AGENTS.md")))
    Files.delete(space.folder.resolve("large.bin"))
    // What aivrelon installs is also what is watched.
    val before = space.look(true)
    Files.writeString(Files.createDirectories(space.folder.resolve("__pycache__")).resolve("a.pyc"), "x")
    Files.writeString(space.folder.resolve(".config.tmp"), "x")
    assertEquals(space.look(true).digest.get.keySet -- before.digest.get.keySet, Set(".config.tmp"))
  }
  root.test("P2-04: resources beside the code of a neighbour stay with it, and code that is too large is not missing") { dir =>
    def write(name: String, text: String) =
      Files.createDirectories(dir.resolve(name).getParent)
      Files.writeString(dir.resolve(name), text)
    write("src/main/resources/META-INF/plugin.xml", """<idea-plugin><name>P</name><actions><action id="a" class="p.Act"/></actions></idea-plugin>""")
    write("src/main/java/p/Act.java", "class Act {}")
    write("other/Helper.java", "class Helper {}")
    write("other/resources/private.properties", "secret=1")
    val source = Porting.read(dir)
    assert(!source.sources.exists(_._1.startsWith("other/")), source.sources.map(_._1))
    assertEquals(source.neighbours.map(_.name), Vector("other"))
    assert(Porting.read(dir, Set("other")).sources.exists(_._1 == "other/resources/private.properties"))
    write("src/main/java/p/Act.java", "x" * 300000)
    val large = Porting.read(dir)
    assert(large.refusal.exists(_.contains("has code")), large.refusal)
    assert(large.missed.exists(line => line.contains("Act.java") && line.contains("larger than 200 KB")), large.missed)
  }
  root.test("P2-05: what does not fit is counted before anything is saved") { dir =>
    val source = Porting.read(PortSamples.lines(dir))
    val commands = (1 to 199).map(n => s"""{"id":"c$n","title":"C","run":["x"]}""").mkString(",")
    val ported = source.copy(report = source.report.copy(manifest = Some(s"""{"commands":[$commands]}""")))
    val mine = """{"id":"a","name":"A","version":"1.0.0","api":1,"commands":[{"id":"x","title":"X","insert":"x"},{"id":"y","title":"Y","insert":"y"},{"id":"z","title":"Z","insert":"z"}]}"""
    val answer = Porting.merge(Answer("ok", Vector(FileChange("plugin.json", None, Some(mine)))), ported).fold(fail(_), identity)
    assertEquals(answer.notes, Vector("2 of the ported commands are left out, because a plugin can have 200: C, C."))
    // What the AI wrote itself may be too much as well.
    val own = (1 to 201).map(n => s"""{"id":"a$n","title":"A","insert":"x"}""").mkString(",")
    val much = mine.replaceFirst("\"commands\":.*", "\"commands\":[" + own + "]}")
    assert(Porting.merge(Answer("ok", Vector(FileChange("plugin.json", None, Some(much)))), ported).left.exists(_.contains("201 commands")))
  }
  root.test("P1-01: only the end of the last line that an answer always has is left out") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Vector("line.txt" -> "a\n", "empty.txt" -> "", "open.txt" -> "a").foreach((name, text) => Files.writeString(space.folder.resolve(name), text))
    def after(raw: String) = Assistant.parse(raw, Some(space.snapshot)).fold(fail(_), identity).changes.map(_.after)
    assertEquals(after(file("line.txt", "a\n")), Vector(Some("a\n\n")))
    assertEquals(after(file("empty.txt", "")), Vector.empty)
    assertEquals(after(file("empty.txt", "x")), Vector(Some("x\n")))
    assertEquals(after(file("open.txt", "a")), Vector.empty)
    assertEquals(after(file("open.txt", "b")), Vector(Some("b")))
    assertEquals(after(file("open.txt", "a\n")), Vector(Some("a\n")))
  }
  root.test("P1-01: a file that Studio does not list is not deleted in silence") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.write(Files.createDirectories(space.folder.resolve("node_modules")).resolve("odd.txt"), Array[Byte](-1, 0))
    assert(Assistant.parse(file("ok.txt", "1") + "=== DELETE: node_modules/odd.txt ===\n", Some(space.snapshot)).left.exists(_.contains("node_modules/odd.txt")))
  }
  test("P1-01: a long change is shown in parts, and nothing of it is left out") {
    val text = (1 to 9000).map(n => s"+line $n").mkString("\n") + "\n" + "x" * 2500 + "\n+the end"
    val parts = Difference.parts(text, 1000)
    assertEquals(parts.mkString, text)
    assert(parts.forall(part => part.nonEmpty && part.length <= 1000))
    assertEquals(Difference.parts("short"), Vector("short"))
  }
  root.test("P1-02: a folder that somebody made meanwhile is not lost by Undo") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.writeString(space.folder.resolve("a"), "file")
    val steps = Saving(space, Vector("a" -> None, "a/deep/b" -> bytes("2"))).fold(trouble => fail(trouble.text), identity)
    // The folders of the AI go and come back when the file cannot be written.
    val changed = picture(space.folder)
    object full extends Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) = if file.endsWith("a") then throw java.io.IOException("the disk is full") else super.write(in, file, bytes, expected)
    assertEquals(Saving.undo(space, steps, full).left.map(_.lost), Left(Vector.empty))
    assertEquals(picture(space.folder), changed)
    Files.createDirectories(space.folder.resolve("a/extra"))
    assert(Saving.undo(space, steps).left.exists(_.reason.contains("a/extra")), "the folder is named")
    assert(Files.isDirectory(space.folder.resolve("a/extra")) && Files.exists(space.folder.resolve("a/deep/b")))
    Files.delete(space.folder.resolve("a/extra"))
    assertEquals(Saving.undo(space, steps), Right(Vector.empty))
    assertEquals(Files.readString(space.folder.resolve("a")), "file")
  }
  root.test("P1-02: a folder that gave way to a file returns, or the message says that it did not") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.writeString(Files.createDirectories(space.folder.resolve("sub/deep")).resolve("x"), "x")
    val before = picture(space.folder)
    val wanted = Vector("sub/deep/x" -> None, "sub" -> bytes("file"))
    val steps = Saving(space, wanted).fold(trouble => fail(trouble.text), identity)
    assertEquals(Saving.undo(space, steps), Right(Vector.empty))
    assertEquals(picture(space.folder), before)
    object stuck extends Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) = throw java.io.IOException("the disk is full")
      override def make(folder: Path) = throw java.io.IOException("no more folders")
    val trouble = Saving(space, wanted, stuck).left.toOption.get
    assertEquals(trouble.lost, Vector("sub/deep/x"))
    assertEquals(trouble.gone.toSet, Set("sub", "sub/deep"))
    assert(trouble.text.contains("could not be made again"), trouble.text)
    assertEquals(Files.readString(trouble.kept.get.resolve("sub/deep/x")), "x")
  }
  root.test("P1-02: a folder that somebody made in place of the one of the AI stays after Undo") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val steps = Saving(space, Vector("d/x" -> bytes("1"))).fold(trouble => fail(trouble.text), identity)
    Files.move(space.folder.resolve("d"), space.folder.resolve("moved"))
    Files.createDirectories(space.folder.resolve("d"))
    assertEquals(Saving.undo(space, steps), Right(Vector.empty))
    assert(Files.isDirectory(space.folder.resolve("d")))
  }
  root.test("P1-01: only what the person saw is replaced or deleted") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val file = Files.writeString(space.folder.resolve("a.txt"), "newest")
    assert(space.write("a.txt", "mine", bytes("seen before")).left.exists(_.contains("Another program")))
    assert(space.write("a.txt", "mine", None).isLeft)
    assert(space.delete("a.txt", bytes("seen before")).isLeft)
    assert(Saving(space, Vector("b.txt" -> bytes("1"), "a.txt" -> bytes("2")), expected = Map("a.txt" -> bytes("seen before")).get).left.exists(_.reason.contains("a.txt")))
    assertEquals(Files.readString(file), "newest")
    assert(!Files.exists(space.folder.resolve("b.txt")))
    // The same between the first and the second file of one answer.
    object busy extends Saving.Disk:
      override def write(in: Workspace, target: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) =
        super.write(in, target, bytes, expected)
        if target.endsWith("b.txt") then { Files.writeString(file, "even newer"); () }
    assert(Saving(space, Vector("b.txt" -> bytes("1"), "a.txt" -> bytes("2")), busy).left.exists(_.lost.isEmpty))
    assertEquals(Files.readString(file), "even newer")
    assert(!Files.exists(space.folder.resolve("b.txt")))
    assertEquals(space.write("a.txt", "mine", bytes("even newer")).map(String(_, "UTF-8")), Right("mine"))
  }
  root.test("P1-01: line ends that become the same and a file that is too large in bytes are told before saving") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    Files.writeString(space.folder.resolve("mixed.txt"), "a\r\nb\nc\n")
    assert(Assistant.parse(file("mixed.txt", "a\nb\nd"), Some(space.snapshot)).exists(_.notes.exists(_.contains("mixed.txt"))))
    assert(Assistant.parse(file("large.txt", "я" * 600000), Some(space.snapshot)).left.exists(_.contains("too large")))
    assertEquals(Difference("a\rb\n", "a\n").contains("␍"), true)
  }
  root.test("P2-02: what was not read is never called the same") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    assert(space.digest.isRight)
    Using.resource(java.io.RandomAccessFile(space.folder.resolve("a.bin").toFile, "rw"))(_.setLength(65L * 1024 * 1024))
    assert(space.digest.left.exists(_.contains("larger than 64 MB")), space.digest.toString)
  }
  root.test("P1-06: a package has everything that the build takes, and its class is there") { dir =>
    val space = Workspace.create(dir, "b")(Kit.addExample("focus-mode", _))
    val hidden = Files.createDirectories(space.folder.resolve("src/.private")).resolve("words.txt")
    Files.writeString(hidden, "x")
    assert(space.pack(dir.resolve("b.aivplugin")).left.exists(_.contains("src/.private/words.txt")))
    Files.delete(hidden)
    val text = space.read("plugin.json").toOption.get
    space.write("plugin.json", text.replace("example.FocusMode", "example.Missing"))
    assert(space.pack(dir.resolve("b.aivplugin")).left.exists(_.contains("example.Missing")))
    assert(!Files.exists(dir.resolve("b.aivplugin")))
  }
  root.test("P2-04: nothing inside another plugin is offered, and code without a module is not taken in silence") { dir =>
    PortSamples.lines(dir)
    PortSamples.outline(dir.resolve("inner"))
    def code(place: String, name: String) = Files.writeString(Files.createDirectories(dir.resolve(place)).resolve(name + ".java"), s"class $name {}")
    code("inner/sub/src/main/java", "Secret")
    code("helper", "Helper")
    val source = Porting.read(dir, Set("inner/sub", "inner"))
    assert(!source.sources.exists((name, _) => name.contains("Secret") || name.contains("Helper")), source.sources.map(_._1))
    assertEquals(source.neighbours.map(found => found.name -> found.plugin), Vector("helper" -> false, "inner" -> true))
    assert(Porting.read(dir, Set("helper")).sources.exists(_._1 == "helper/Helper.java"))
    // The plugin lies in a folder, and the code beside it belongs to the chosen folder itself.
    val outer = dir.resolve("outer")
    PortSamples.lines(outer.resolve("plugin"))
    Files.writeString(Files.createDirectories(outer.resolve("src/main/java")).resolve("Root.java"), "class Root {}")
    assertEquals(Porting.read(outer).neighbours.map(found => found.name -> found.label), Vector("" -> "the chosen folder itself"))
    val whole = Porting.read(outer, Set(""))
    assert(whole.sources.exists(_._1.endsWith("Root.java")) && whole.neighbours.isEmpty)
  }
  root.test("P3-01: words that were not sent are kept whole, however long they are") { dir =>
    val drafts = Drafts(dir.resolve(".drafts"))
    assertEquals(drafts.read("idea"), "")
    val long = "слово " * 20000
    assert(drafts.keep("idea", long))
    assertEquals(drafts.read("idea"), long)
    assert(drafts.keep("idea", " "))
    assertEquals(drafts.read("idea"), "")
    assertEquals(Drafts.join("first", "second"), "first\n\nsecond")
    assertEquals(Drafts.join("first", " "), "first")
    assertEquals(Drafts.join("first", "first"), "first")
    assertEquals(Drafts.join("first", "first and more"), "first and more")
    assertEquals(Drafts.join("fix", "prefix"), "fix\n\nprefix")
  }
  root.test("P3-01: a window keeps the words that another one wrote") { dir =>
    val (a, b) = (Drafts(dir.resolve(".drafts")), Drafts(dir.resolve(".drafts")))
    assertEquals(Vector(a, b).map(_.open("x")), Vector("", ""))
    assert(a.keep("x", "of a"))
    // Nobody touched the field of this window.
    assert(b.keep("x", ""))
    assertEquals(a.read("x"), "of a")
    // Both wrote: nothing is lost, and nothing is there twice when the window goes on.
    assert(b.keep("x", "of b"))
    assertEquals(a.read("x"), "of a\n\nof b")
    assert(b.keep("x", "of b, longer"))
    assertEquals(a.read("x"), "of a\n\nof b, longer")
    // The words of this window were sent, those of the other one were not.
    assert(b.keep("x", ""))
    assertEquals(a.read("x"), "of a")
    // Who saw everything may take everything away.
    assertEquals(b.open("x"), "of a")
    assert(b.keep("x", ""))
    assertEquals(a.read("x"), "")
  }
  root.test("P1-02: one place under two spellings is refused before anything is written") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val before = picture(space.folder)
    Vector(Vector("A" -> bytes("1"), "a/b" -> bytes("2")), Vector("Sub/x" -> bytes("1"), "sub/y" -> bytes("2"))).foreach { wanted =>
      assert(Saving(space, wanted).isLeft, wanted.map(_._1).toString)
      assertEquals(picture(space.folder), before)
    }
  }
  root.test("P1-06: a jar stays out of the package however its name is written") { dir =>
    val space = Workspace.create(dir, "b")(Kit.addExample("focus-mode", _))
    val text = space.read("plugin.json").toOption.get
    val jar = space.manifest.toOption.get.jar.get
    Vector("./" + jar, "lib/" + jar).foreach { name =>
      assertEquals(space.write("plugin.json", text.replace("\"" + jar + "\"", "\"" + name + "\"")), Right(()))
      Files.createDirectories(space.folder.resolve("lib"))
      Files.writeString(space.folder.resolve(name), "an old jar")
      assertEquals(space.pack(dir.resolve("b.aivplugin")), Right(()))
      // One in a folder is built again and goes along for an aivrelon that cannot build it there.
      val along = if name.startsWith("lib/") then Set(name) else Set.empty[String]
      assertEquals(names(dir.resolve("b.aivplugin")), Set("plugin.json", "src/example/FocusMode.java") ++ along, name)
      along.foreach(jar => Using.resource(ZipFile(dir.resolve("b.aivplugin").toFile))(zip => assert(zip.getEntry(jar).getSize > 100, "the old jar was taken")))
      Files.delete(space.folder.resolve(name))
    }
  }
  root.test("P2-03: a hidden script and a content under the old time are seen too") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val script = Files.writeString(space.folder.resolve(".run.py"), "1")
    val (stamp, digest) = (space.stamp, space.digest)
    Files.writeString(script, "22")
    assertNotEquals(space.stamp, stamp)
    val time = Files.getLastModifiedTime(script)
    val now = space.digest
    assertNotEquals(now, digest)
    Files.writeString(script, "33")
    Files.setLastModifiedTime(script, time)
    assertNotEquals(space.digest, now)
  }
  root.test("P2-06: old packages take no place among the files") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addExample("todo-list", _))
    (1 to 600).foreach(n => Files.writeString(space.folder.resolve(f"0$n%03d." + (if n % 2 == 0 then "aivplugin" else "AIVPACKAGE")), ""))
    assert(space.files.contains("main.py") && !space.files.exists(Workspace.packed))
    assertEquals(space.pack(dir.resolve("a.aivplugin")), Right(()))
    assertEquals(names(dir.resolve("a.aivplugin")), Set("plugin.json", "main.py"))
  }
  test("A line without an end is not read from its beginning again and again") {
    val journal = Journal("Codex", 1, () => 0)
    journal.take()
    val began = System.nanoTime()
    (1 to 100000).foreach(_ => journal.heard("some words without an end ", false))
    assertEquals(journal.take(), Vector.empty)
    journal.heard("\n=== FILE: a.py ===\n", false)
    assertEquals(journal.take(), Vector("Writing a.py"))
    assert(System.nanoTime() - began < 10e9.toLong)
  }
  test("A long answer is followed without reading it again and again") {
    val journal = Journal("Codex", 1, () => 0)
    journal.take()
    val part = """{"type":"stream_event","event":{"delta":{"text":"some words\\nand more of them "}}}""" + "\n"
    val began = System.nanoTime()
    (1 to 60000).foreach(_ => journal.heard(part, false))
    Vector("=== FI", "LE: a.py", " ===", "\\nx\\n=== FILE: b.py ===").foreach(text => journal.heard(s"""{"type":"stream_event","event":{"delta":{"text":"$text"}}}""" + "\n", false))
    assertEquals(journal.take(), Vector("Writing a.py", "Writing b.py"))
    assert(System.nanoTime() - began < 20e9.toLong)
  }
  root.test("P1-02: earlier contents that lie elsewhere are found again") { dir =>
    assume(!PlatformTools.windows, "the rights of a folder are others there")
    val parent = Files.createDirectories(dir.resolve("closed"))
    val space = Workspace.create(parent, "a")(Kit.addStarter)
    space.write("one.txt", "1")
    object dying extends Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) =
        if expected.isEmpty || !Files.readString(file).startsWith("1") then throw java.io.IOException("the disk is gone")
        super.write(in, file, bytes, expected)
    val rights = Files.getPosixFilePermissions(parent)
    Files.setPosixFilePermissions(parent, java.nio.file.attribute.PosixFilePermissions.fromString("r-xr-xr-x"))
    try
      val kept = Saving(space, Vector("one.txt" -> bytes("2"), "two.txt" -> bytes("2")), dying).left.toOption.get.kept.get
      try
        assertNotEquals(kept.getParent, parent)
        // Another program that looks at the same folder finds it too.
        assertEquals(Saving.unfinished(Workspace(space.folder)), Vector(kept))
        assertEquals(Files.readString(kept.resolve("one.txt")), "1")
        // A save that works leaves no trace of its own there.
        assert(Saving(space, Vector("one.txt" -> bytes("3"))).isRight)
        assertEquals(Saving.unfinished(space), Vector(kept))
      finally PluginStore.delete(kept)
      assertEquals(Saving.unfinished(space), Vector.empty)
    finally Files.setPosixFilePermissions(parent, rights): Unit
  }
  root.test("P1-02: a file that could not come back is told, and its contents are kept") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    space.write("one.txt", "1")
    object stuck extends Saving.Disk:
      override def delete(in: Workspace, file: Path, expected: Array[Byte]) =
        Files.move(file, file.resolveSibling("elsewhere"))
        throw Workspace.Stranded("The file is elsewhere", null)
    val trouble = Saving(space, Vector("one.txt" -> None), stuck).left.toOption.get
    assertEquals(trouble.lost, Vector("one.txt"))
    assertEquals(Files.readString(trouble.kept.get.resolve("one.txt")), "1")
    assert(Saving.broken(space))
  }
  root.test("P1-02: a folder that somebody made at the same moment is not removed by Undo") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    object late extends Saving.Disk:
      override def make(folder: Path) =
        Files.createDirectory(folder)
        super.make(folder)
    val steps = Saving(space, Vector("d/x" -> bytes("1")), late).fold(trouble => fail(trouble.text), identity)
    assertEquals(Saving.undo(space, steps), Right(Vector.empty))
    assert(Files.isDirectory(space.folder.resolve("d")) && !Files.exists(space.folder.resolve("d/x")))
  }
  root.test("P1-06: settings of other tools are named too, and nothing new is left out in silence") { dir =>
    val space = Workspace.create(dir, "a")(folder => Kit.addStarter(folder))
    Files.writeString(Files.createDirectories(space.folder.resolve(".vscode")).resolve("config.json"), "{}")
    val known = space.leftOut.toOption
    assertEquals(known, Some(Vector(".vscode/config.json")))
    assertEquals(space.pack(dir.resolve("a.aivplugin"), known), Right(()))
    Files.writeString(space.folder.resolve(".later"), "x")
    assert(space.pack(dir.resolve("b.aivplugin"), known).left.exists(_.contains(".later")))
    Files.delete(space.folder.resolve(".later"))
    // A new file in a folder that was agreed to is new all the same.
    Files.writeString(space.folder.resolve(".vscode/tasks.json"), "{}")
    assert(space.pack(dir.resolve("b.aivplugin"), known).left.exists(_.contains(".vscode/tasks.json")))
    assert(!Files.exists(dir.resolve("b.aivplugin")))
    // What aivrelon does not install, because it is half written, is no change.
    val before = space.look(true)
    Files.writeString(space.folder.resolve(".aivrelon-cache.tmp"), "x")
    assert(before.differs(space.look(true)))
    val now = space.look(true)
    Files.writeString(space.folder.resolve(s".aivrelon-studio-${java.util.UUID.randomUUID}.tmp"), "x")
    assert(!now.differs(space.look(true)))
  }
  root.test("P2-04: a module that has only resources can be chosen, and the licence of the whole folder is only a candidate") { dir =>
    PortSamples.outline(dir.resolve("plugins/marks"))
    val look = Files.createDirectories(dir.resolve("look/resources/themes"))
    Files.writeString(dir.resolve("look/build.gradle"), "")
    Files.writeString(look.resolve("Look.theme.json"), """{"name":"Look","dark":true,"ui":{}}""")
    Files.writeString(Files.createDirectories(dir.resolve("plain/resources")).resolve("more.properties"), "a=b")
    assertEquals(Porting.read(dir).neighbours, Vector(Neighbour("look", 0, 1, false), Neighbour("plain", 0, 1, false)))
    // One that was chosen still says what is in it.
    assertEquals(Porting.read(dir, Set("look")).taken, Vector(Neighbour("look", 0, 1, false)))
    Files.writeString(dir.resolve("look/resources/LICENSE"), "MIT License\n")
    assertEquals(Neighbour("look", 0, 1, false).title, "look (1 resource)")
    val chosen = Porting.read(dir, Set("look")).report
    assert(chosen.manifest.exists(_.contains("\"Look\"")))
    // The licence of the repository may be about something else, and there may be two of them.
    Files.deleteIfExists(dir.resolve("plugins/marks/LICENSE"))
    Files.writeString(dir.resolve("LICENSE"), "MIT License\n")
    Files.writeString(dir.resolve("LICENSE.other"), "Apache License\nVersion 2.0\n")
    // That of another module is only a candidate too, and it is said where it lies.
    val both = Porting.read(dir, Set("look")).report
    if !both.licenceFrom.contains("LICENSE") then
      assert(both.licenceFrom.exists(from => from.contains("look/resources/LICENSE") && from.contains("check that it holds")), both.licenceFrom.toString)
    val source = Porting.read(dir)
    assume(source.report.licenceFrom.nonEmpty, "the sample has a licence of its own")
    assert(source.report.text.contains("check that it holds for this plugin"), source.report.text)
    assert(source.report.licence.exists(_.contains(" or ")), source.report.licence.toString)
    Porting.remember(dir, source.report)
    assert(Porting.reminder(dir).exists(_.contains("check that it holds")), Porting.reminder(dir).toString)
  }
  root.test("P1-01: what another program writes while a file is replaced is never lost") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val path = Files.writeString(space.folder.resolve("a.txt"), "first")
    val stop = java.util.concurrent.atomic.AtomicBoolean()
    def text = Try(Files.readString(path)).toOption
    // The other program writes its version, waits a moment and notes what stands in its place then.
    @volatile var followed = Vector.empty[(String, String)]
    val other = Thread.ofPlatform.start { () =>
      var number = 0
      while !stop.get do
        number += 1
        val mine = s"theirs $number"
        val temp = Files.writeString(space.folder.resolve("other.tmp"), mine)
        if Try(Files.move(temp, path, java.nio.file.StandardCopyOption.REPLACE_EXISTING, java.nio.file.StandardCopyOption.ATOMIC_MOVE)).isSuccess then
          Thread.sleep(2)
          text.filter(_.startsWith("ours")).foreach(now => followed :+= mine -> now)
    }
    // Studio replaces only what it has read before.
    val read = scala.collection.mutable.HashMap.empty[String, String]
    // On a slow computer the two may not meet for long: it goes on until they did.
    val end = System.nanoTime() + 30_000_000_000L
    try Iterator.from(1).takeWhile(number => number <= 1500 || (followed.isEmpty || read.isEmpty) && System.nanoTime() < end).foreach { number =>
      for before <- text; _ <- space.write("a.txt", s"ours $number", bytes(before)).toOption do read(s"ours $number") = before
    }
    finally
      stop.set(true)
      other.join()
    def origin(name: String): String = if name.startsWith("ours") then origin(read(name)) else name
    assert(followed.nonEmpty && read.nonEmpty)
    followed.foreach((theirs, ours) => assertEquals(origin(ours), theirs))
    assertEquals(space.stranded, Vector.empty)
    assert(!Saving.broken(space))
  }
  root.test("P1-02: copies of a save are found by their folder and not by a similar name, and a plugin without plugin.json is found") { dir =>
    val (one, two) = (Workspace.create(dir, "counter")(Kit.addStarter), Workspace.create(dir, "counter-demo")(Kit.addStarter))
    val text = Files.readString(two.folder.resolve("plugin.json"))
    object dying extends Saving.Disk:
      override def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]) =
        if expected.isEmpty then
          Files.delete(in.folder.resolve("plugin.json"))
          throw java.io.IOException("the disk is gone")
        super.write(in, file, bytes, expected)
    val trouble = Saving(two, Vector("plugin.json" -> bytes("{}"), "two.txt" -> bytes("2")), dying).left.toOption.get
    assertEquals(trouble.lost, Vector("plugin.json"))
    assertEquals(Saving.unfinished(one), Vector.empty)
    assertEquals(Saving.unfinished(two), trouble.kept.toVector)
    assert(Saving.earlier(two).contains(two.folder.toString) && Saving.earlier(two).contains(trouble.kept.get.toString))
    assertEquals(Workspace.list(dir).toSet, Set(one.folder, two.folder))
    Files.writeString(two.folder.resolve("plugin.json"), text)
    Saving.accept(two, Saving.failures(two))
    assert(!Workspace.isPlugin(Files.createDirectories(dir.resolve("nothing"))))
  }
  root.test("P2-02: only two whole looks prove that a result is still about these files") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val (whole, shallow) = (space.look(true), space.look(false))
    assert(whole.proves(space.look(true)))
    assert(!whole.differs(shallow) && !whole.proves(shallow) && !shallow.proves(whole))
  }
  root.test("P1-01: what is told about a file that is not shown and its digest are about the same bytes") { dir =>
    val space = Workspace.create(dir, "a")(Kit.addStarter)
    val path = space.folder.resolve("a.png")
    Files.write(path, Array[Byte](1, -1, 2))
    assertEquals(space.print("a.png").map(_.shown), Some(false))
    Files.writeString(path, "my notes")
    assertEquals(space.print("a.png").map(_.shown), Some(true))
  }
  root.test("P2-05: two Studios that change their servers at once lose none, and a key goes with the last server") { dir =>
    val prefs = java.util.prefs.Preferences.userRoot().node("aivrelon-studio-test/servers/settings/" + java.util.UUID.randomUUID)
    try
      val studios = Vector.fill(2)(Ai.Registry(prefs, dir.resolve("lock")))
      val all = (1 to 20).toVector.map(number => Ai.Server(s"Server $number", "http://127.0.0.1:1/v1", "m"))
      val threads = all.zipWithIndex.map((server, index) => Thread.ofPlatform.start(() => studios(index % 2).change(now => (now :+ server, ()))))
      threads.foreach(_.join())
      assertEquals(Ai.load(prefs).toSet, all.toSet)
    finally prefs.removeNode()
  }
  root.test("P2-06: exactly as many files as Studio shows are all of them") { dir =>
    val space = Workspace(Files.createDirectories(dir.resolve("a")))
    (1 to Workspace.maxFiles).foreach(number => Files.writeString(space.folder.resolve(s"$number.txt"), "x"))
    assert(space.snapshot.whole && space.files.size == Workspace.maxFiles)
    Files.writeString(space.folder.resolve("more.txt"), "x")
    assert(!space.snapshot.whole && space.files.size == Workspace.maxFiles)
  }
  test("P3: what is cut from a request says so, and the end of a report stays") {
    val report = "start" + "x" * 20000 + "the reason"
    val prompt = Assistant.prompt("Fix it", None, Vector("w" * 3000), Some(report))
    assert(prompt.contains("the reason") && prompt.contains("RESULT OF THE LAST CHECK\n\nstart"))
    assertEquals("characters are left out here".r.findAllIn(prompt).size, 2)
    assertEquals(Assistant.shorten("abc", 3), "abc")
    val names = Vector.tabulate(250)(number => s"File$number.java")
    val source = PortSource(Path.of("x"), forge.PortReport("P", "1", "", None, false, Vector.empty, Vector.empty, None), Vector("A.java" -> "class A {}"), names)
    val sent = Porting.material(source)
    assert(sent.contains("File199.java") && !sent.contains("File200.java") && sent.contains("50 more"), sent.take(300))
  }
