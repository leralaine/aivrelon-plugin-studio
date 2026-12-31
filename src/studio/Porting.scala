package studio

import com.google.gson.{GsonBuilder, JsonArray, JsonObject, JsonParser}
import forge.{JetBrainsImport, PluginError, PluginFormat, PluginManifest, PluginProblem, PortLevel, PortReport}
import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** A folder beside the plugin with code or with resources, such as themes and templates. That of another plugin is never
  * taken.
  */
case class Neighbour(name: String, code: Int, resources: Int, plugin: Boolean):
  /** `name` is the folder; the chosen folder itself has none. */
  def label: String = if name.isEmpty then "the chosen folder itself" else name
  def title: String = label + Vector(Option.when(code > 0)(if code == 1 then "1 file of code" else s"$code files of code"),
    Option.when(resources > 0)(if resources == 1 then "1 resource" else s"$resources resources")).flatten.mkString(" (", ", ", ")")

/** The source code of a JetBrains plugin. `sources` is all that the AI may see, `omitted` are files that did not fit. */
case class PortSource(folder: Path, report: PortReport, sources: Vector[(String, String)], omitted: Vector[String],
                      /** Other modules with code or resources, which stay here unless the person wants them too. */
                      neighbours: Vector[Neighbour] = Vector.empty,
                      /** Those that the person chose. */
                      added: Set[String] = Set.empty,
                      /** The same with what is in them. */
                      taken: Vector[Neighbour] = Vector.empty,
                      /** Why some of the omitted files were not even read. */
                      unread: Map[String, String] = Map.empty):
  def id: String = JetBrainsImport.slug(report.name)
  private def isCode(name: String): Boolean = !name.endsWith(".xml") && !name.endsWith(".properties")
  private def code: Boolean = sources.exists((name, _) => isCode(name))
  /** The omitted files with the reason. */
  def missed: Vector[String] = omitted.map(name => name + " — " + unread.getOrElse(name, s"no place left among ${Porting.maxText / 1000},000 characters"))
  /** Why the AI cannot take part, if it cannot. */
  def refusal: Option[String] =
    if report.paid then Some("This is a paid plugin, so Studio does not port its code.")
    else if !report.parts.exists(_.level == PortLevel.WithAi) then Some("There are no actions or tool windows that an AI could rewrite.")
    else if !code && omitted.exists(isCode) then Some(s"The plugin has code, but none of it can go to an AI. A file may have up to ${Porting.maxFile / 1000} KB, all of them together ${Porting.maxText / 1000},000 characters.")
    else if !code && neighbours.exists(_.code > 0) then Some("The module with plugin.xml has no Java or Kotlin code. It may be in the modules beside it.")
    else if !code then Some("There is no Java or Kotlin code in this folder. Choose the folder with the source code of the plugin.")
    else None

/** Turns the source code of a JetBrains plugin into a plugin of aivrelon. The old code is only read, never started. */
object Porting:
  val maxText = 300000
  val maxFile = 200000
  private val maxFiles = 20000
  private val places = Vector("src/main/resources/META-INF/plugin.xml", "resources/META-INF/plugin.xml", "META-INF/plugin.xml")
  private val skipped = Set("build", "out", "target", "node_modules", "test", "tests", "testData", "testdata", "androidTest", "integrationTest", "uiTest", "gradle", "buildSrc")
  private def refuse(text: String) = throw PluginError(Vector(PluginProblem("", text)))

  private val resources = Vector("src/main/resources/", "resources/")
  private val builds = Set("build.gradle", "build.gradle.kts", "pom.xml", "build.sbt", "BUILD.bazel")

  /** `added` are the modules beside the plugin that are taken too, by their folders. */
  def read(folder: Path, added: Set[String] = Set.empty): PortSource =
    val root = folder.toRealPath()
    val files = walk(root)
    val described = files.filter(_.split('/').takeRight(2).mkString("/") == "META-INF/plugin.xml")
    val module = described match
      case Vector() => refuse("There is no META-INF/plugin.xml here. Choose the folder with the source code of a JetBrains plugin.")
      case found =>
        // The plugin of the chosen folder itself wins over those in the folders inside it.
        val own = places.find(found.contains).toVector
        (if own.nonEmpty then own else found) match
          case Vector(one) => moduleOf(one)
          case several => refuse("There are several plugins in this folder. Choose the folder of one of them:\n" + several.take(10).map("•  " + _.stripSuffix("/META-INF/plugin.xml")).mkString("\n"))
    // Every file belongs to the nearest module around it: a folder with "src", with a build file or with a plugin.
    val plugins = described.map(moduleOf).toSet
    val modules = plugins ++ files.flatMap { name =>
      val place = ("/" + name).split("/src/", 2)
      // A folder beside the plugin may have nothing but resources.
      val loose = ("/" + name).split("/resources/", 2)
      Option.when(place.size == 2)(place.head.stripPrefix("/")) ++
        Option.when(place.size == 1 && loose.size == 2 && loose.head.nonEmpty && loose.head != "/" + module)(loose.head.stripPrefix("/")) ++
        Option.when(builds(name.split('/').last) || name.endsWith(".iml"))(name.split('/').init.mkString("/"))
    } + ""
    def nearest(name: String): String =
      Iterator.iterate(name)(path => path.take(path.lastIndexOf('/').max(0))).drop(1).find(path => path.isEmpty || modules(path)).get
    def inside(name: String, folder: String) = folder.isEmpty || name.startsWith(folder + "/")
    val ordered = files.exists(name => inside(name, module) && isCode(name) && name.stripPrefix(module).stripPrefix("/").startsWith("src/"))
    def within(name: String) = name.stripPrefix(module).stripPrefix("/")
    // The folders of such code: what lies beside it there, its resources too, is of the same module.
    val loose = if !ordered then Set.empty[String] else files.filter(name => isCode(name) && nearest(name) == module && within(name).contains('/'))
      .map(within(_).takeWhile(_ != '/')).toSet - "src" - "resources" - "META-INF"
    /** Everything inside another plugin belongs to that one, its modules included. Code beside the "src" of the plugin has
      * no sign of whose it is, so its folder counts as a module that the person may choose.
      */
    def owner(name: String): String =
      plugins.filter(other => other != module && inside(name, other) && !inside(module + "/", other)).toVector.sortBy(_.length).headOption.getOrElse {
        val one = nearest(name)
        val first = within(name).takeWhile(_ != '/')
        if one == module && within(name).contains('/') && loose(first) then (if one.isEmpty then "" else one + "/") + first
        else one
      }
    def mine(name: String) =
      val one = owner(name)
      one == module || added(one) && !plugins(one)
    val home = if module.isEmpty then root else root.resolve(module)
    // The importer reads the folder of the plugin. What the chosen modules outside of it bring is named one by one.
    val beside = files.filter(name => !inside(name, module) && mine(name)).flatMap { name =>
      val inner = name.stripPrefix(owner(name)).stripPrefix("/")
      resources.find(inner.startsWith).map(place => inner.stripPrefix(place) -> root.resolve(name))
    }
    val read = JetBrainsImport.read(home, name => mine(if module.isEmpty then name else module + "/" + name), beside)
    // A module without its own licence may have that of the whole folder. Nobody but the person can tell.
    // One of a chosen module is about that module at first.
    def licence(name: String) = name.matches("(?i)(licen[sc]e|copying)([.-][a-z0-9.-]+)?")
    val whole = files.filter(name => licence(name) || added(owner(name)) && mine(name) && {
        val inner = name.stripPrefix(owner(name)).stripPrefix("/")
        licence(resources.find(inner.startsWith).fold(inner)(inner.stripPrefix(_)))
      })
      .flatMap(name => text(root.resolve(name)).toOption.flatMap(JetBrainsImport.licenceName).map(_ -> name))
    val report = if read.licence.nonEmpty || whole.isEmpty then read
      else read.copy(licence = Some(whole.map(_._1).distinct.mkString(" or ")), licenceFrom = Some(whole.map(_._2).mkString(", ") + candidate))
    // Translations and code of tests say nothing new.
    val useful = files.filter(name => name.matches("(.*/)?META-INF/[^/]+\\.xml") || name.endsWith(".java") || name.endsWith(".kt") ||
      (name.endsWith(".properties") && name.contains("/resources/") || name.startsWith("resources/") && name.endsWith(".properties")) && !name.matches(".*_[a-z]{2}(_[A-Za-z]+)?\\.properties"))
    val own = useful.filter(mine)
    val found = own.map(name => name -> text(root.resolve(name)))
    val (sources, omitted) = choose(found.collect { case (name, Right(text)) => name -> text })
    val unread = found.collect { case (name, Left(reason)) => name -> reason }
    def isResource(name: String) = resources.exists(name.stripPrefix(owner(name)).stripPrefix("/").startsWith)
    def counts(names: Vector[String]) = names.filter(name => isCode(name) || isResource(name)).groupBy(owner).toVector.sortBy(_._1)
      .map { (name, all) =>
        val (code, rest) = all.partition(isCode)
        Neighbour(name, code.size, rest.size, plugins(name))
      }
    val taken = counts(files.filter(name => mine(name) && added(owner(name))))
    // One that was chosen and has nothing here any more stays in the list, so that it can be left out.
    val gone = (added -- taken.map(_.name) - module).filterNot(plugins).toVector.sorted.map(Neighbour(_, 0, 0, false))
    PortSource(root, report, sources, omitted ++ unread.map(_._1), counts(files.filterNot(mine)), added, taken ++ gone, unread.toMap)
  private val candidate = ", which is not of the plugin itself: check that it holds for this plugin"
  /** So many names of files that do not fit go to the AI. */
  val maxNamed = 200
  private def licence(report: PortReport): String = report.licence.fold("")(name =>
    name + report.licenceFrom.filter(_.endsWith(candidate)).fold("")(file => s" (from $file)"))
  private def isCode(name: String): Boolean = name.endsWith(".java") || name.endsWith(".kt")
  private def moduleOf(descriptor: String): String =
    places.find(place => descriptor == place || descriptor.endsWith("/" + place)).fold("")(place => descriptor.stripSuffix(place).stripSuffix("/"))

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
  private def text(file: Path): Either[String, String] = Try {
    if Files.size(file) > maxFile then Left(s"larger than ${maxFile / 1000} KB") else Right(Files.readString(file).replace("\r\n", "\n"))
  }.getOrElse(Left("cannot be read as text"))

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
      "Licence of the original: " + (if source.report.licence.isEmpty then "unknown" else licence(source.report)) + ". Author: " + (if source.report.vendor.isEmpty then "unknown" else source.report.vendor) + ".",
      if ready.isEmpty then "" else "Studio adds these parts by itself, do not write them: " + ready.map(part => s"${part.count} ${part.what}").mkString(", ") + ".",
      if source.omitted.isEmpty then "" else "These files were too much to show. Do not guess what they do; leave out what depends on them:\n" + source.omitted.take(maxNamed).mkString("\n") +
        (if source.omitted.size > maxNamed then s"\n(…and ${source.omitted.size - maxNamed} more that are not named here)" else ""),
      "SOURCE CODE OF THE JETBRAINS PLUGIN\n\n" + source.sources.map((name, text) => s"<<< $name\n$text\n>>>").mkString("\n")
    ).filter(_.nonEmpty).mkString("\n\n")

  /** Puts the parts that came over by themselves into the plugin.json of the AI. */
  def merge(answer: Answer, source: PortSource): Either[String, Answer] = Try {
    val change = answer.changes.find(_.name == PluginManifest.fileName).get
    val json = JsonParser.parseString(change.after.get).getAsJsonObject
    val kinds = Vector("commands", "snippets", "themes")
    // Whatever the AI wrote beyond the limit would make the whole plugin invalid.
    kinds.find(key => json.has(key) && json.getAsJsonArray(key).size > maxItems).foreach(key =>
      throw PluginError(Vector(PluginProblem("", s"The AI wrote ${json.getAsJsonArray(key).size} $key, and a plugin can have $maxItems. Ask again for fewer."))))
    Vector("id" -> source.id, "name" -> source.report.name, "version" -> source.report.version).foreach(json.addProperty(_, _))
    if source.report.vendor.nonEmpty then json.addProperty("author", source.report.vendor)
    val left = source.report.manifest.toVector.flatMap { text =>
      val ready = JsonParser.parseString(text).getAsJsonObject
      kinds.filter(ready.has).map(key => key -> join(json, key, ready.getAsJsonArray(key))).filter(_._2.nonEmpty)
    }
    val notes = left.map((key, names) => s"${names.size} of the ported $key are left out, because a plugin can have $maxItems: ${names.mkString(", ")}.")
    val text = GsonBuilder().setPrettyPrinting().disableHtmlEscaping().create().toJson(json) + "\n"
    answer.copy(changes = answer.changes.map(item => if item eq change then item.copy(after = Some(text)) else item), notes = answer.notes ++ notes)
  }.toEither.left.map {
    case error: PluginError => error.getMessage
    case _ => "The plugin.json from the AI cannot be read. Try again."
  }
  private val maxItems = PluginFormat.maxItems
  /** Returns the names of those that did not fit. */
  private def join(json: JsonObject, key: String, more: JsonArray): Vector[String] =
    val all = Option(json.getAsJsonArray(key)).getOrElse(JsonArray())
    val fits = (maxItems - all.size).max(0)
    val left = more.iterator().asScala.drop(fits).map { item =>
      val part = item.getAsJsonObject
      Vector("title", "name", "prefix", "id").find(part.has).fold("?")(part.get(_).getAsString)
    }.toVector
    def ids = all.iterator().asScala.flatMap(item => Option(item.getAsJsonObject.get("id")).map(_.getAsString)).toSet
    more.iterator().asScala.take(fits).foreach { item =>
      val part = item.getAsJsonObject
      if part.has("id") && ids(part.get("id").getAsString) then
        val name = part.get("id").getAsString
        part.addProperty("id", Iterator.from(2).map(number => s"$name-$number").find(!ids(_)).get)
      all.add(part)
    }
    json.add(key, all)
    left

  // Whose plugin it was. A hidden file, so it goes neither to the AI nor into a package.
  private[studio] val origin = ".jetbrains"
  def remember(folder: Path, report: PortReport): Unit =
    Files.writeString(folder.resolve(origin), Vector(report.name, report.vendor, licence(report)).map(_.replaceAll("\\s+", " ")).mkString("\n"))
  /** What to think about before the plugin is given to others; None for a plugin that was not ported. */
  def reminder(folder: Path): Option[String] = Try(Files.readString(folder.resolve(origin))).toOption.map { text =>
    val parts = text.split("\n", -1).toVector.padTo(3, "")
    val author = if parts(1).isEmpty then "" else " by " + parts(1)
    s"It was made from the JetBrains plugin ${parts(0)}$author. " +
      (if parts(2).isEmpty then "No licence was found. For yourself you can use it; ask the author before you give it to others."
       else s"Its licence: ${parts(2)}. Before you give the plugin to others, look at what this licence asks for.")
  }
