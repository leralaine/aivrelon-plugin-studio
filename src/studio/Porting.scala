package studio

import com.google.gson.{GsonBuilder, JsonArray, JsonObject, JsonParser}
import forge.{JetBrainsImport, PluginError, PluginManifest, PluginProblem, PortLevel, PortReport}
import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** The source code of a JetBrains plugin. `sources` is all that the AI may see, `omitted` are files that did not fit. */
case class PortSource(folder: Path, report: PortReport, sources: Vector[(String, String)], omitted: Vector[String]):
  def id: String = JetBrainsImport.slug(report.name)
  private def code: Boolean = sources.exists((name, _) => !name.endsWith(".xml") && !name.endsWith(".properties"))
  /** Why the AI cannot take part, if it cannot. */
  def refusal: Option[String] =
    if report.paid then Some("This is a paid plugin, so Studio does not port its code.")
    else if !report.parts.exists(_.level == PortLevel.WithAi) then Some("There are no actions or tool windows that an AI could rewrite.")
    else if !code then Some("There is no Java or Kotlin code in this folder. Choose the folder with the source code of the plugin.")
    else None

/** Turns the source code of a JetBrains plugin into a plugin of aivrelon. The old code is only read, never started. */
object Porting:
  val maxText = 300000
  private val maxFile = 200000
  private val maxFiles = 20000
  private val places = Vector("src/main/resources/META-INF/plugin.xml", "resources/META-INF/plugin.xml", "META-INF/plugin.xml")
  private val skipped = Set("build", "out", "target", "node_modules", "test", "tests", "testData", "testdata", "androidTest", "integrationTest", "uiTest", "gradle", "buildSrc")
  private def refuse(text: String) = throw PluginError(Vector(PluginProblem("", text)))

  def read(folder: Path): PortSource =
    val root = folder.toRealPath()
    val files = walk(root)
    val described = files.filter(_.split('/').takeRight(2).mkString("/") == "META-INF/plugin.xml")
    val module = described match
      case Vector() => refuse("There is no META-INF/plugin.xml here. Choose the folder with the source code of a JetBrains plugin.")
      case found =>
        // The plugin of the chosen folder itself wins over those in the folders inside it.
        val own = places.find(found.contains).toVector
        (if own.nonEmpty then own else found) match
          case Vector(one) => places.find(place => one == place || one.endsWith("/" + place)).fold("")(place => one.stripSuffix(place).stripSuffix("/"))
          case several => refuse("There are several plugins in this folder. Choose the folder of one of them:\n" + several.take(10).map("•  " + _.stripSuffix("/META-INF/plugin.xml")).mkString("\n"))
    val home = if module.isEmpty then root else root.resolve(module)
    val read = JetBrainsImport.read(home)
    val report = if read.licence.nonEmpty then read else read.copy(licence =
      files.find(_.matches("(?i)(licen[sc]e|copying)([.-][a-z0-9.-]+)?")).flatMap(name => text(root.resolve(name))).flatMap(JetBrainsImport.licenceName))
    // Translations and code of tests say nothing new.
    val useful = files.filter(name => name.matches("(.*/)?META-INF/[^/]+\\.xml") || name.endsWith(".java") || name.endsWith(".kt") ||
      (name.endsWith(".properties") && name.contains("/resources/") || name.startsWith("resources/") && name.endsWith(".properties")) && !name.matches(".*_[a-z]{2}(_[A-Za-z]+)?\\.properties"))
    val (sources, omitted) = choose(useful.flatMap(name => text(root.resolve(name)).map(name -> _)))
    val unread = useful.filterNot(name => sources.exists(_._1 == name) || omitted.contains(name))
    PortSource(root, report, sources, omitted ++ unread)

  private def walk(root: Path): Vector[String] =
    val found = mutable.ArrayBuffer.empty[String]
    Files.walkFileTree(root, new SimpleFileVisitor[Path]:
      override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
        val name = dir.getFileName.toString
        // "test" may also be a part of a package name, so only folders outside of the sources are left out.
        val inside = root.relativize(dir).toString.replace('\\', '/').matches("(.*/)?(main|src)/(java|kotlin)/.*")
        if dir != root && (name.startsWith(".") || !inside && skipped(name)) then FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
      override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
        if info.isRegularFile && !file.getFileName.toString.startsWith(".") then found += root.relativize(file).toString.replace('\\', '/')
        if found.size > maxFiles then refuse("This folder has too many files. Choose the folder of the plugin itself.")
        FileVisitResult.CONTINUE
      override def visitFileFailed(file: Path, error: java.io.IOException): FileVisitResult = FileVisitResult.CONTINUE)
    found.toVector.sorted
  private def text(file: Path): Option[String] =
    if Files.size(file) > maxFile then None else Try(Files.readString(file)).toOption.map(_.replace("\r\n", "\n"))

  /** Everything when it fits. Otherwise the descriptions, the classes of actions and panels, and then the classes that those mention. */
  private[studio] def choose(files: Vector[(String, String)], limit: Int = maxText): (Vector[(String, String)], Vector[String]) =
    val (descriptions, rest) = files.partition(_._1.endsWith(".xml"))
    if files.map(_._2.length.toLong).sum <= limit then (descriptions ++ rest, Vector.empty)
    else
      val classes = rest.groupBy((name, _) => name.split('/').last.replaceAll("\\.[a-z]+$", ""))
      val element = "<(?:action|toolWindow|statusBarWidgetFactory)\\b[^>]*>".r
      val attribute = "\\b(?:class|factoryClass|implementation|implementationClass)\\s*=\\s*\"([^\"]+)\"".r
      val first = descriptions.flatMap((_, text) => element.findAllIn(text)).flatMap(attribute.findAllMatchIn(_).map(_.group(1).split("[.$]").last))
      val word = "\\b[A-Z][A-Za-z0-9_]*\\b".r
      val taken = mutable.LinkedHashMap.empty[String, String]
      var size = 0
      def take(file: (String, String)): Boolean =
        val fits = !taken.contains(file._1) && size + file._2.length <= limit
        if fits then
          taken += file
          size += file._2.length
        fits
      descriptions.foreach(take)
      val queue = mutable.Queue.from(first)
      val seen = mutable.HashSet.from(first)
      while queue.nonEmpty do
        classes.getOrElse(queue.dequeue(), Vector.empty).filter(take).foreach((_, text) => word.findAllIn(text).filter(name => classes.contains(name) && seen.add(name)).foreach(queue.enqueue(_)))
      rest.filter(_._1.endsWith(".properties")).foreach(take)
      (taken.toVector, files.map(_._1).filterNot(taken.contains))

  /** What the AI gets besides the ordinary rules. Paths on this computer stay here. */
  def material(source: PortSource): String =
    val ready = source.report.parts.filter(_.level == PortLevel.Ready)
    Vector(
      Kit.text("PORTING.md").trim,
      s"In plugin.json write \"id\": \"${source.id}\", \"name\": ${com.google.gson.JsonPrimitive(source.report.name)}, \"version\": \"${source.report.version}\".",
      "Licence of the original: " + source.report.licence.getOrElse("unknown") + ". Author: " + (if source.report.vendor.isEmpty then "unknown" else source.report.vendor) + ".",
      if ready.isEmpty then "" else "Studio adds these parts by itself, do not write them: " + ready.map(part => s"${part.count} ${part.what}").mkString(", ") + ".",
      if source.omitted.isEmpty then "" else "These files were too much to show. Do not guess what they do; leave out what depends on them:\n" + source.omitted.take(200).mkString("\n"),
      "SOURCE CODE OF THE JETBRAINS PLUGIN\n\n" + source.sources.map((name, text) => s"<<< $name\n$text\n>>>").mkString("\n")
    ).filter(_.nonEmpty).mkString("\n\n")

  /** Puts the parts that came over by themselves into the plugin.json of the AI. */
  def merge(answer: Answer, source: PortSource): Either[String, Answer] = Try {
    val change = answer.changes.find(_.name == PluginManifest.fileName).get
    val json = JsonParser.parseString(change.after.get).getAsJsonObject
    Vector("id" -> source.id, "name" -> source.report.name, "version" -> source.report.version).foreach(json.addProperty(_, _))
    if source.report.vendor.nonEmpty then json.addProperty("author", source.report.vendor)
    source.report.manifest.foreach { text =>
      val ready = JsonParser.parseString(text).getAsJsonObject
      Vector("commands", "snippets", "themes").filter(ready.has).foreach(key => join(json, key, ready.getAsJsonArray(key)))
    }
    val text = GsonBuilder().setPrettyPrinting().disableHtmlEscaping().create().toJson(json) + "\n"
    answer.copy(changes = answer.changes.map(item => if item eq change then item.copy(after = Some(text)) else item))
  }.toEither.left.map(_ => "The plugin.json from the AI cannot be read. Try again.")
  private def join(json: JsonObject, key: String, more: JsonArray): Unit =
    val all = Option(json.getAsJsonArray(key)).getOrElse(JsonArray())
    def ids = all.iterator().asScala.flatMap(item => Option(item.getAsJsonObject.get("id")).map(_.getAsString)).toSet
    more.iterator().asScala.takeWhile(_ => all.size < 200).foreach { item =>
      val part = item.getAsJsonObject
      if part.has("id") && ids(part.get("id").getAsString) then
        val name = part.get("id").getAsString
        part.addProperty("id", Iterator.from(2).map(number => s"$name-$number").find(!ids(_)).get)
      all.add(part)
    }
    json.add(key, all)

  // Whose plugin it was. A hidden file, so it goes neither to the AI nor into a package.
  private val origin = ".jetbrains"
  def remember(folder: Path, report: PortReport): Unit =
    Files.writeString(folder.resolve(origin), Vector(report.name, report.vendor, report.licence.getOrElse("")).map(_.replaceAll("\\s+", " ")).mkString("\n"))
  /** What to think about before the plugin is given to others; None for a plugin that was not ported. */
  def reminder(folder: Path): Option[String] = Try(Files.readString(folder.resolve(origin))).toOption.map { text =>
    val parts = text.split("\n", -1).toVector.padTo(3, "")
    val author = if parts(1).isEmpty then "" else " by " + parts(1)
    s"It was made from the JetBrains plugin ${parts(0)}$author. " +
      (if parts(2).isEmpty then "No licence was found. For yourself you can use it; ask the author before you give it to others."
       else s"Its licence: ${parts(2)}. Before you give the plugin to others, look at what this licence asks for.")
  }
