package studio

import com.google.gson.JsonParser
import forge.{PluginCheck, PluginManifest}
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** Two small plugins in the way they are written for IntelliJ IDEA. They were made for these tests. */
object PortSamples:
  private def put(root: Path, files: (String, String)*): Path =
    files.foreach { (name, text) =>
      val file = root.resolve(name)
      Files.createDirectories(file.getParent)
      Files.writeString(file, text)
    }
    root
  /** Actions in Kotlin, with a live template that comes over by itself. */
  def lines(root: Path): Path = put(root,
    "LICENSE" -> "MIT License\n\nCopyright (c) 2026 Sample Author\n",
    "build.gradle.kts" -> "plugins { id(\"org.jetbrains.intellij.platform\") }\n",
    ".env" -> "TOKEN=do-not-send",
    "src/test/kotlin/sample/LinesTest.kt" -> "class LinesTest",
    "src/main/resources/messages/Lines.properties" -> "done=Lines changed: {0}\n",
    "src/main/resources/messages/Lines_de.properties" -> "done=Zeilen: {0}\n",
    "src/main/resources/liveTemplates/Lines.xml" ->
      """<templateSet group="Lines"><template name="todoline" value="// TODO $WHAT$" description="A to-do"><variable name="WHAT" expression="" defaultValue="&quot;later&quot;" alwaysStopAt="true"/><context><option name="JAVA_CODE" value="true"/></context></template></templateSet>""",
    "src/main/resources/META-INF/plugin.xml" ->
      """<idea-plugin>
        |  <id>sample.lines</id>
        |  <name>Line Tools</name>
        |  <version>2.1</version>
        |  <vendor>Sample Author</vendor>
        |  <depends>com.intellij.modules.platform</depends>
        |  <extensions defaultExtensionNs="com.intellij">
        |    <defaultLiveTemplates file="/liveTemplates/Lines.xml"/>
        |  </extensions>
        |  <actions>
        |    <group id="Lines" text="Line Tools" popup="true">
        |      <add-to-group group-id="EditorPopupMenu" anchor="last"/>
        |      <action id="Lines.Sort" class="sample.SortLinesAction" text="Sort Lines"/>
        |      <action id="Lines.Unique" class="sample.UniqueLinesAction" text="Remove Duplicate Lines"/>
        |    </group>
        |  </actions>
        |</idea-plugin>""".stripMargin,
    "src/main/kotlin/sample/LinesAction.kt" ->
      """package sample
        |
        |import com.intellij.openapi.actionSystem.*
        |import com.intellij.openapi.command.WriteCommandAction
        |import com.intellij.openapi.project.DumbAwareAction
        |
        |abstract class LinesAction : DumbAwareAction() {
        |    abstract fun change(lines: List<String>): List<String>
        |
        |    override fun getActionUpdateThread() = ActionUpdateThread.BGT
        |    override fun update(e: AnActionEvent) {
        |        e.presentation.isEnabledAndVisible = e.getData(CommonDataKeys.EDITOR) != null
        |    }
        |    override fun actionPerformed(e: AnActionEvent) {
        |        val editor = e.getData(CommonDataKeys.EDITOR) ?: return
        |        val document = editor.document
        |        val selection = editor.selectionModel
        |        // Without a selection the whole file is changed.
        |        val start = if (selection.hasSelection()) document.getLineStartOffset(document.getLineNumber(selection.selectionStart)) else 0
        |        val end = if (selection.hasSelection()) selection.selectionEnd else document.textLength
        |        val text = document.charsSequence.subSequence(start, end).toString()
        |        val newline = text.endsWith("\n")
        |        val result = change(text.removeSuffix("\n").split("\n")).joinToString("\n") + if (newline) "\n" else ""
        |        WriteCommandAction.runWriteCommandAction(e.project) { document.replaceString(start, end, result) }
        |    }
        |}
        |""".stripMargin,
    "src/main/kotlin/sample/SortLinesAction.kt" -> "package sample\n\nclass SortLinesAction : LinesAction() {\n    override fun change(lines: List<String>) = lines.sortedWith(String.CASE_INSENSITIVE_ORDER)\n}\n",
    "src/main/kotlin/sample/UniqueLinesAction.kt" -> "package sample\n\nclass UniqueLinesAction : LinesAction() {\n    override fun change(lines: List<String>) = lines.distinct()\n}\n")
  /** A tool window in Java, and an inspection that cannot come over. */
  def outline(root: Path): Path = put(root,
    "resources/META-INF/plugin.xml" ->
      """<idea-plugin>
        |  <id>sample.marks</id>
        |  <name>Marks</name>
        |  <vendor>Sample Author</vendor>
        |  <extensions defaultExtensionNs="com.intellij">
        |    <toolWindow id="Marks" anchor="right" factoryClass="sample.MarksFactory"/>
        |    <localInspection language="JAVA" displayName="Empty catch" implementationClass="sample.EmptyCatchInspection"/>
        |  </extensions>
        |</idea-plugin>""".stripMargin,
    "src/sample/MarksFactory.java" ->
      """package sample;
        |
        |import com.intellij.openapi.editor.Document;
        |import com.intellij.openapi.fileEditor.*;
        |import com.intellij.openapi.project.Project;
        |import com.intellij.openapi.vfs.VirtualFile;
        |import com.intellij.openapi.wm.*;
        |import com.intellij.ui.components.*;
        |import com.intellij.ui.content.ContentFactory;
        |import javax.swing.*;
        |import java.awt.BorderLayout;
        |
        |/** Lists the TODO and FIXME lines of the open file. A click goes to the line. */
        |public class MarksFactory implements ToolWindowFactory {
        |    @Override
        |    public void createToolWindowContent(Project project, ToolWindow window) {
        |        DefaultListModel<String> rows = new DefaultListModel<>();
        |        JBList<String> list = new JBList<>(rows);
        |        JButton refresh = new JButton("Refresh");
        |        refresh.addActionListener(e -> fill(project, rows));
        |        list.addListSelectionListener(e -> {
        |            String row = list.getSelectedValue();
        |            VirtualFile[] files = FileEditorManager.getInstance(project).getSelectedFiles();
        |            if (row != null && files.length > 0)
        |                new OpenFileDescriptor(project, files[0], Integer.parseInt(row.split(":")[0]) - 1, 0).navigate(true);
        |        });
        |        JPanel panel = new JPanel(new BorderLayout());
        |        panel.add(refresh, BorderLayout.NORTH);
        |        panel.add(new JBScrollPane(list));
        |        window.getContentManager().addContent(ContentFactory.getInstance().createContent(panel, "", false));
        |        fill(project, rows);
        |    }
        |
        |    private void fill(Project project, DefaultListModel<String> rows) {
        |        rows.clear();
        |        VirtualFile[] files = FileEditorManager.getInstance(project).getSelectedFiles();
        |        if (files.length == 0) return;
        |        Document document = FileDocumentManager.getInstance().getDocument(files[0]);
        |        String[] lines = document.getText().split("\n");
        |        for (int i = 0; i < lines.length; i++)
        |            if (lines[i].contains("TODO") || lines[i].contains("FIXME")) rows.addElement((i + 1) + ": " + lines[i].strip());
        |    }
        |}
        |""".stripMargin,
    "src/sample/EmptyCatchInspection.java" -> "package sample;\n\npublic class EmptyCatchInspection extends com.intellij.codeInspection.LocalInspectionTool {}\n")

class PortingTest extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(900, "s")
  private val root = FunFixture[Path](_ => Files.createTempDirectory("aivrelon-port-test-").toRealPath(), dir =>
    Iterator.continually(Try(Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse).foreach(Files.delete)))
      .take(20).tapEach(done => if done.isFailure then Thread.sleep(100)).find(_.isSuccess))
  private def change(name: String, text: String) = FileChange(name, None, Some(text))
  private val fromAi = """{"id":"wrong","name":"Wrong","version":"9.0.0","api":1,"main":"main.py","permissions":["files.read","files.write"],"commands":[{"id":"sort","title":"Sort Lines"}]}"""

  root.test("The source code is read, but not tests, translations, build files and secrets") { dir =>
    val source = Porting.read(PortSamples.lines(dir))
    assertEquals(source.sources.map(_._1).toSet, Set("src/main/resources/META-INF/plugin.xml", "src/main/resources/messages/Lines.properties",
      "src/main/kotlin/sample/LinesAction.kt", "src/main/kotlin/sample/SortLinesAction.kt", "src/main/kotlin/sample/UniqueLinesAction.kt"))
    assertEquals((source.id, source.report.version, source.report.licence, source.refusal, source.omitted), ("line-tools-jb", "2.1.0", Some("MIT License"), None, Vector.empty))
    val prompt = Assistant.prompt("Port it", None, Vector.empty, None, Some(source))
    Vector("Rules for porting a JetBrains plugin", "class SortLinesAction", "\"line-tools-jb\"", "MIT License", "1 snippet", "Never ask for a permission").foreach(part => assert(prompt.contains(part), part))
    Vector("do-not-send", dir.toString, "LinesTest", "Zeilen").foreach(part => assert(!prompt.contains(part), part))
    assert(!Assistant.prompt("Hello", None, Vector.empty, None).contains("JETBRAINS PLUGIN"))
  }

  root.test("The plugin is found inside a project, and its licence above it") { dir =>
    PortSamples.outline(dir.resolve("plugins/marks"))
    Files.writeString(dir.resolve("LICENSE.md"), "# Apache License\n")
    val source = Porting.read(dir)
    assertEquals((source.report.name, source.report.licence, source.refusal), ("Marks", Some("Apache License"), None))
    assert(source.sources.exists(_._1.endsWith("MarksFactory.java")))
    PortSamples.lines(dir.resolve("plugins/lines"))
    assert(Try(Porting.read(dir)).failed.get.getMessage.contains("several plugins"))
    assert(Try(Porting.read(Files.createDirectory(dir.resolve("empty")))).failed.get.getMessage.contains("no META-INF/plugin.xml"))
  }

  root.test("Paid plugins and plugins without code or actions do not go to the AI") { dir =>
    val descriptor = PortSamples.lines(dir).resolve("src/main/resources/META-INF/plugin.xml")
    val text = Files.readString(descriptor)
    Files.writeString(descriptor, text.replace("<vendor>", "<product-descriptor code=\"PX\" release-date=\"20260101\" release-version=\"1\"/><vendor>"))
    assert(Porting.read(dir).refusal.exists(_.contains("paid")))
    Files.writeString(descriptor, text.replaceAll("(?s)<actions>.*</actions>", ""))
    assert(Porting.read(dir).refusal.exists(_.contains("no actions")))
    Files.writeString(descriptor, text)
    Files.move(dir.resolve("src/main/kotlin"), dir.resolve("kotlin.txt"))
    Files.delete(dir.resolve("src/test/kotlin/sample/LinesTest.kt"))
    Using.resource(Files.walk(dir.resolve("kotlin.txt")))(_.iterator().asScala.filter(Files.isRegularFile(_)).toVector).foreach(Files.delete)
    assert(Porting.read(dir).refusal.exists(_.contains("source code")))
  }

  test("When a plugin is too large, its actions and what they use go first") {
    val xml = "META-INF/plugin.xml" -> """<idea-plugin><actions><action id="a" class="x.Run"/></actions><extensions><localInspection implementationClass="x.Check"/></extensions></idea-plugin>"""
    val files = Vector("x/Check.java" -> ("class Check " + "c" * 500), "x/Helper.java" -> "class Helper", "x/Run.java" -> "class Run { Helper h; }", xml)
    val (taken, left) = Porting.choose(files, 400)
    assertEquals(taken.map(_._1), Vector("META-INF/plugin.xml", "x/Run.java", "x/Helper.java"))
    assertEquals(left, Vector("x/Check.java"))
    assertEquals(Porting.choose(files, 5000)._2, Vector.empty)
  }

  root.test("The parts that come over by themselves join the plugin of the AI") { dir =>
    val source = Porting.read(PortSamples.lines(dir))
    val merged = Porting.merge(Answer("ok", Vector(change("main.py", "x"), change("plugin.json", fromAi))), source).fold(fail(_), identity)
    val manifest = PluginManifest.parse(merged.changes(1).after.get).fold(problems => fail(problems.mkString), identity)
    assertEquals((manifest.id, manifest.name, manifest.version, manifest.commands.size, manifest.snippets.map(_.name)), ("line-tools-jb", "Line Tools", "2.1.0", 1, Vector("todoline")))
    assertEquals(merged.changes.head, change("main.py", "x"))
    assert(Porting.merge(Answer("", Vector(change("plugin.json", "{"))), source).isLeft)
    // A command of the AI and one that came over may have the same id.
    val tools = source.copy(report = source.report.copy(manifest = Some("""{"commands":[{"id":"sort","title":"Sort","run":["sort"]}]}""")))
    val json = JsonParser.parseString(Porting.merge(Answer("", Vector(change("plugin.json", fromAi))), tools).fold(fail(_), identity).changes.head.after.get).getAsJsonObject
    assertEquals(json.getAsJsonArray("commands").asScala.map(_.getAsJsonObject.get("id").getAsString).toVector, Vector("sort", "sort-2"))
  }

  root.test("Studio remembers whose plugin it was, the package does not carry it") { dir =>
    val source = Porting.read(PortSamples.lines(dir.resolve("source")))
    val made = Workspace.create(dir, source.id) { folder =>
      forge.JetBrainsImport.make(source.report, folder)
      Porting.remember(folder, source.report)
    }
    assert(Porting.reminder(made.folder).exists(text => text.contains("Line Tools by Sample Author") && text.contains("MIT License")))
    assertEquals(made.files, Vector("plugin.json"))
    val report = PluginCheck(made.folder)
    assert(report.ok, report.toString)
    assertEquals(made.pack(dir.resolve("a.aivplugin")), Right(()))
    assertEquals(Using.resource(java.util.zip.ZipFile(dir.resolve("a.aivplugin").toFile))(_.size), 1)
    assertEquals(Porting.reminder(dir), None)
  }

  /** Costs real requests, so it runs only on demand: AIVRELON_REAL_AI=Claude (or ChatGPT, Kimi). */
  Vector("actions" -> PortSamples.lines, "a panel" -> PortSamples.outline).foreach { (what, sample) =>
    root.test("A real AI ports a plugin with " + what) { dir =>
      val name = Option(System.getenv("AIVRELON_REAL_AI")).getOrElse("")
      assume(name.nonEmpty, "Only on demand")
      val source = Porting.read(sample(dir.resolve("source")))
      val result = Ai.ask(Ai.Program(forge.CliKind.valueOf(name)), Assistant.prompt("Port this JetBrains plugin to aivrelon.", None, Vector.empty, None, Some(source)), Secrets.system(java.util.prefs.Preferences.userRoot()))
        .fold(fail(_), _.result.get(9, java.util.concurrent.TimeUnit.MINUTES))
      assertEquals(result.exitCode, 0, result.combinedOutput)
      val answer = Assistant.parse(result.stdout, None).flatMap(Porting.merge(_, source)).fold(fail(_), identity)
      val made = Workspace.create(dir, "made")(folder => answer.changes.foreach(item => Workspace(folder).write(item.name, item.after.get)))
      Option(System.getenv("AIVRELON_KEEP")).foreach(target => answer.changes.foreach(item => Workspace(Files.createDirectories(Path.of(target, source.id))).write(item.name, item.after.get)))
      val report = PluginCheck(made.folder)
      println(answer.text + "\n\n" + answer.changes.map(item => "--- " + item.name + "\n" + item.after.getOrElse("")).mkString("\n") + "\n" + report)
      assert(report.ok, report.toString)
    }
  }
