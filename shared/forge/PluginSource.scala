package forge

import com.google.gson.{JsonArray, JsonElement, JsonNull, JsonObject, JsonParser}
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** Where a plugin comes from and how aivrelon builds it: the `source` block of plugin.json. See specs/aivrelon-24. */
case class PluginSource(repository: String, ref: String, build: String, platforms: Vector[String]):
  /** A plugin without a list of systems works on all of them. */
  def supports(system: String): Boolean = platforms.isEmpty || platforms.contains(system)

/** What was installed from a repository. Kept beside the plugin as `.source.json`. */
case class SourceRecord(repository: String, ref: String, method: String, commit: Option[String])

/** One plugin in the catalog. The catalog only lists; installing still goes through the repository and its permissions. */
case class CatalogEntry(id: String, name: String, repository: String, ref: String, description: String)

object PluginSource:
  val builds: Vector[String] = Vector("none", "javac")
  val systems: Vector[String] = Vector("mac", "windows", "linux")
  /** How a repository is fetched: the archive from GitHub, or git. */
  val methods: Vector[String] = Vector("archive", "git")
  val recordFile = ".source.json"

  private val repositoryPattern = "https://github\\.com/([A-Za-z0-9_.-]+)/([A-Za-z0-9_.-]+?)(?:\\.git)?/?".r
  private val refPattern = "[A-Za-z0-9][A-Za-z0-9._/-]{0,199}".r

  /** Owner and name of a GitHub repository, or None for any other address. */
  def parseRepository(url: String): Option[(String, String)] = url.trim match
    case repositoryPattern(owner, name) => Some(owner -> name)
    case _ => None

  def repositoryProblem(url: String): Option[String] =
    Option.when(parseRepository(url).isEmpty)("Use the address of a GitHub repository, for example https://github.com/owner/aivrelon-plugin-name.")

  /** The same repository always has the same address, however it was written. */
  def normalize(url: String): Option[String] = parseRepository(url).map((owner, name) => s"https://github.com/$owner/$name")

  def validRef(ref: String): Boolean = refPattern.matches(ref) && !ref.contains("..") && !ref.endsWith("/")

  /** The archive GitHub makes for a tag, a branch or a commit. */
  def archiveUrl(repository: String, ref: String): Either[String, String] =
    parseRepository(repository) match
      case None => Left("Not a GitHub repository.")
      case Some((owner, name)) =>
        if validRef(ref) then Right(s"https://github.com/$owner/$name/archive/$ref.zip")
        else Left("The ref is not valid.")

  /** The system this copy of aivrelon runs on, as plugin.json names it. */
  def system: String = if PlatformTools.mac then "mac" else if PlatformTools.windows then "windows" else "linux"

  def writeRecord(dir: Path, record: SourceRecord): Unit =
    val json = JsonObject()
    json.addProperty("repository", record.repository)
    json.addProperty("ref", record.ref)
    json.addProperty("method", record.method)
    json.add("commit", record.commit.fold[JsonElement](JsonNull.INSTANCE)(com.google.gson.JsonPrimitive(_)))
    Files.writeString(dir.resolve(recordFile), json.toString)

  def readRecord(dir: Path): Option[SourceRecord] =
    Try(JsonParser.parseString(Files.readString(dir.resolve(recordFile)))).toOption.flatMap {
      case json: JsonObject =>
        def text(key: String): Option[String] = Option(json.get(key)).collect { case value if value.isJsonPrimitive => value.getAsString }
        for
          repository <- text("repository")
          ref <- text("ref")
          method <- text("method")
        yield SourceRecord(repository, ref, method, text("commit"))
      case _ => None
    }

/** The catalog file: a list of plugins, read from the main repository. */
object PluginCatalog:
  val address = "https://raw.githubusercontent.com/leralaine/aivrelon/main/catalog.json"

  def parse(text: String): Either[String, Vector[CatalogEntry]] =
    Try(JsonParser.parseString(text)).toOption match
      case None => Left("catalog.json is not valid JSON.")
      case Some(array: JsonArray) => entries(array)
      case Some(_) => Left("catalog.json must be a list of plugins.")

  private def entries(array: JsonArray): Either[String, Vector[CatalogEntry]] =
    array.asScala.toVector.zipWithIndex.foldLeft[Either[String, Vector[CatalogEntry]]](Right(Vector.empty)) {
      case (Left(error), _) => Left(error)
      case (Right(found), (element, index)) => entry(element, index).map(found :+ _)
    }

  private def entry(element: JsonElement, index: Int): Either[String, CatalogEntry] =
    element match
      case json: JsonObject =>
        def text(key: String): Option[String] = Option(json.get(key)).collect { case value if value.isJsonPrimitive => value.getAsString }.map(_.trim)
        val where = s"Plugin ${index + 1} in catalog.json"
        (text("id"), text("name"), text("repository"), text("ref")) match
          case (Some(id), Some(name), Some(repository), Some(ref)) if id.nonEmpty && name.nonEmpty =>
            if PluginSource.repositoryProblem(repository).isDefined then Left(s"$where: the repository is not a GitHub address.")
            else if !PluginSource.validRef(ref) then Left(s"$where: the ref is not valid.")
            else Right(CatalogEntry(id, name, repository, ref, text("description").getOrElse("")))
          case _ => Left(s"$where needs id, name, repository and ref.")
      case _ => Left(s"Plugin ${index + 1} in catalog.json must be an object.")
