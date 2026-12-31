package forge

import com.google.gson.{JsonArray, JsonElement, JsonNull, JsonObject, JsonParser}
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** Where a plugin comes from and how aivrelon builds it: the `source` block of plugin.json. See specs/aivrelon-24. */
case class PluginSource(repository: String, ref: String, build: String, platforms: Vector[String]):
  /** A plugin without a list of systems works on all of them. */
  def supports(system: String): Boolean = platforms.isEmpty || platforms.contains(system)

/** Where an installed plugin came from. Kept beside the plugin as `.source.json`, the one record aivrelon writes there.
  * A plugin from a repository has the method "archive" or "git". One from the catalog has the method "catalog": for a
  * package its address as `repository`, its version as `ref` and its digest as `sha256`; for a folder of a repository
  * the repository, the ref with the folder after a colon, and the commit.
  */
case class SourceRecord(
  repository: String,
  ref: String,
  method: String,
  commit: Option[String],
  sha256: Option[String] = None
):
  def fromCatalog: Boolean = method == PluginSource.catalogMethod

/** Where a plugin of the catalog comes from. */
enum CatalogOrigin:
  /** A package with the digest that the catalog on `main` promises: the trust root. */
  case Package(url: String, sha256: String, size: Long)

  /** A repository whose plugin.json names it, built as its source block says: the older way. */
  case Repository(repository: String, ref: String)

  /** A folder inside a GitHub repository at a ref, for example an example of the aivrelon repository. */
  case Folder(repository: String, ref: String, path: String)

/** One plugin in the catalog. An entry of the older form has only id, name, repository and ref: then version, API and
  * what the plugin may do are learnt from the repository itself, and the user is asked after it is fetched.
  */
case class CatalogEntry(
  id: String,
  name: String,
  description: String,
  source: CatalogOrigin,
  version: Option[String] = None,
  api: Option[ApiVersion] = None,
  systems: Vector[String] = Vector.empty,
  access: PluginLevel = PluginLevel.Simple,
  permissions: Set[PluginPermission] = Set.empty,
  runs: Vector[String] = Vector.empty,
  needs: Vector[String] = Vector.empty,
  /** What it starts, part by part. None in a catalog from before this was written there. */
  starts: Option[Vector[PluginStart]] = None
):
  /** Whether the catalog itself says what the plugin may do: then the user is asked before anything is fetched, and the
    * download must be no more than that.
    */
  def described: Boolean = !source.isInstanceOf[CatalogOrigin.Repository]

/** What the catalog shows for one entry on this computer. */
enum CatalogState:
  case Available
  case Installed(version: String)
  case UpdateAvailable(installed: String, offered: String)

  /** This aivrelon cannot use it; the reason is for the user. */
  case Unfit(reason: String)

/** The catalog as it was read: what this aivrelon can show, what it could not read and whether it is the saved copy. */
case class CatalogList(entries: Vector[CatalogEntry], skipped: Vector[String] = Vector.empty, saved: Boolean = false)

object PluginSource:
  val builds: Vector[String] = Vector("none", "javac")
  val systems: Vector[String] = Vector("mac", "windows", "linux")

  /** How a repository is fetched: the archive from GitHub, or git. */
  val methods: Vector[String] = Vector("archive", "git")
  val recordFile = ".source.json"
  val catalogMethod = "catalog"

  private val repositoryPattern = "https://github\\.com/([A-Za-z0-9_.-]+)/([A-Za-z0-9_.-]+?)(?:\\.git)?/?".r
  private val refPattern = "[A-Za-z0-9][A-Za-z0-9._/-]{0,199}".r

  /** Owner and name of a GitHub repository, or None for any other address. */
  def parseRepository(url: String): Option[(String, String)] = url.trim match
    case repositoryPattern(owner, name) => Some(owner -> name)
    case _                              => None

  def repositoryProblem(url: String): Option[String] =
    Option.when(
      parseRepository(url).isEmpty
    )("Use the address of a GitHub repository, for example https://github.com/owner/aivrelon-plugin-name.")

  /** The same repository always has the same address, however it was written. */
  def normalize(url: String): Option[String] =
    parseRepository(url).map((owner, name) => s"https://github.com/$owner/$name")

  def validRef(ref: String): Boolean = refPattern.matches(ref) && !ref.contains("..") && !ref.endsWith("/")

  /** The archive GitHub makes for a tag, a branch or a commit. */
  def archiveUrl(repository: String, ref: String): Either[String, String] =
    parseRepository(repository) match
      case None                => Left("Not a GitHub repository.")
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
    record.sha256.foreach(json.addProperty("sha256", _))
    Files.writeString(dir.resolve(recordFile), json.toString)

  def readRecord(dir: Path): Option[SourceRecord] =
    Try(JsonParser.parseString(Files.readString(dir.resolve(recordFile)))).toOption.flatMap {
      case json: JsonObject =>
        def text(key: String): Option[String] =
          Option(json.get(key)).collect { case value if value.isJsonPrimitive => value.getAsString }
        for
          repository <- text("repository")
          ref <- text("ref")
          method <- text("method")
        yield SourceRecord(repository, ref, method, text("commit"), text("sha256"))
      case _ => None
    }

/** The catalog file: a list of plugins, read from the main repository. scripts/catalog.sh writes it. */
object PluginCatalog:
  val address = "https://raw.githubusercontent.com/leralaine/aivrelon/main/catalog.json"

  /** The release of this repository that holds the packages of the catalog. No package comes from anywhere else. */
  val packages = "https://github.com/leralaine/aivrelon/releases/download/plugins/"

  /** Why a package may not be downloaded from `url`, or None: only a file of the release above, without a way out. */
  def packageUrlProblem(url: String): Option[String] =
    Option.when(
      !url.startsWith(packages) || url.length == packages.length || url.contains("..") || url.contains("?") ||
        url.contains("#") || url.drop(packages.length).contains("/") || url.contains("\\")
    )(s"A package comes only from $packages, not from $url.")

  /** A folder inside a repository: plain names with `/`, no way up. */
  def validFolder(path: String): Boolean =
    path.matches("[A-Za-z0-9._-]+(/[A-Za-z0-9._-]+){0,9}") && !path.split('/').exists(_.matches("\\.+"))

  /** What the window says when the catalog shows no plugin: why, and where else plugins come from. "The catalog is
    * empty." was all it said, whether nothing was published or the list could not be read (aivrelon-137).
    */
  def nothingShown(read: Either[String, CatalogList]): Vector[String] =
    val why = read match
      case Left(message) => Vector("The catalog could not be read: " + message, "Try again in a moment.")
      case Right(list) if list.entries.isEmpty && list.skipped.nonEmpty =>
        Vector(s"This aivrelon cannot read the ${list.skipped.size} plugins of the catalog. Update aivrelon.")
      case Right(list) if list.saved => Vector("The network is not available, and the saved list has no plugin.")
      case Right(list) => Vector("Nothing is published in the catalog yet.").filter(_ => list.entries.isEmpty)
    if read.exists(_.entries.nonEmpty) then why
    else
      why :+
        ("A plugin also comes as a file or a folder (Install file..., Install folder...) or from a repository " +
          "(From GitHub...). How to write one: docs/plugins in the repository of aivrelon.")

  /** Reads the list. An entry this version cannot read is left out and named in `skipped`, so one entry of a newer form
    * does not hide the others; entries of another kind (packs) are not plugins and are left out quietly.
    */
  def parse(text: String): Either[String, CatalogList] =
    Try(JsonParser.parseString(text)).toOption match
      case None                   => Left("catalog.json is not valid JSON.")
      case Some(array: JsonArray) =>
        val read = array.asScala.toVector.zipWithIndex.flatMap((element, index) => entry(element, index))
        val entries = read.collect { case Right(found) => found }
        val doubled = entries.map(_.id).diff(entries.map(_.id).distinct).toSet
        Right(CatalogList(
          entries.filterNot(found => doubled(found.id)),
          read.collect { case Left(problem) => problem } ++ doubled.toVector.sorted.map(id =>
            s"\"$id\" is in catalog.json more than once."
          )
        ))
      case Some(_) => Left("catalog.json must be a list of plugins.")

  private def entry(element: JsonElement, index: Int): Option[Either[String, CatalogEntry]] =
    val where = s"Plugin ${index + 1} in catalog.json"
    element match
      case json: JsonObject =>
        def text(key: String, from: JsonObject = json): Option[String] =
          Option(from.get(key)).collect { case value if value.isJsonPrimitive => value.getAsString }.map(_.trim)
        def texts(key: String): Vector[String] = Option(json.get(key)).collect {
          case list: JsonArray =>
            list.asScala.toVector.collect { case value if value.isJsonPrimitive => value.getAsString }
        }.getOrElse(Vector.empty)
        val kind = text("kind").getOrElse("plugin")
        Option.when(kind == "plugin") {
          val packaged = Option(json.get("package")).collect { case found: JsonObject => found }
          val origin: Either[String, CatalogOrigin] = packaged match
            case Some(found) =>
              val size = Option(found.get("size")).filter(_.isJsonPrimitive).flatMap(value =>
                Try(value.getAsLong).toOption
              )
              (text("url", found), text("sha256", found).map(_.toLowerCase), size) match
                case (Some(url), Some(sha), Some(size)) =>
                  if PluginCatalog.packageUrlProblem(url).nonEmpty then
                    Left(s"$where: the package is not in the releases of aivrelon.")
                  else if !Packages.validDigest(sha) then Left(s"$where: the SHA-256 of the package is not valid.")
                  else if size <= 0 then Left(s"$where: the size of the package is not valid.")
                  else Right(CatalogOrigin.Package(url, sha, size))
                case _ => Left(s"$where: the package needs url, sha256 and size.")
            case None =>
              (text("repository"), text("ref")) match
                case (Some(repository), Some(ref)) =>
                  if PluginSource.repositoryProblem(repository).isDefined then
                    Left(s"$where: the repository is not a GitHub address.")
                  else if !PluginSource.validRef(ref) then Left(s"$where: the ref is not valid.")
                  else
                    text("path") match
                      case None => Right(CatalogOrigin.Repository(repository, ref))
                      case Some(path) if PluginCatalog.validFolder(path) =>
                        Right(CatalogOrigin.Folder(repository, ref, path))
                      case Some(_) => Left(s"$where: the path is not a folder inside the repository.")
                case _ => Left(s"$where needs a package, or a repository and a ref.")
          val access = text("access").getOrElse("simple") match
            case "simple" => Right(PluginLevel.Simple)
            case "script" => Right(PluginLevel.Script)
            case "full"   => Right(PluginLevel.FullAccess)
            case other    => Left(s"$where: unknown access \"$other\".")
          val permissions = texts("permissions").map(key => PluginPermission.values.find(_.key == key).toRight(key))
          for
            id <- text("id").filter(_.matches(PluginFormat.idPattern)).toRight(s"$where needs a valid id.")
            name <- text("name").filter(_.nonEmpty).toRight(s"$where needs a name.")
            origin <- origin
            version <- text("version") match
              case Some(found) if !found.matches(PluginFormat.versionPattern) =>
                Left(s"$where: the version is not three numbers.")
              case found => Right(found)
            api <- text("api") match
              case Some(found) => ApiVersion.parse(found).map(Some(_)).toRight(s"$where: the API is not valid.")
              case None        => Right(None)
            access <- access
            _ <- permissions.collectFirst { case Left(key) => s"$where: unknown permission \"$key\"." }.toLeft(())
            _ <- texts("systems").find(!PluginSource.systems.contains(_)).map(found =>
              s"$where: unknown system \"$found\"."
            ).toLeft(())
            _ <- Either.cond(
              origin.isInstanceOf[CatalogOrigin.Repository] || version.nonEmpty && api.nonEmpty,
              (),
              s"$where: a package or a folder needs its version and API."
            )
          yield CatalogEntry(
            id,
            name,
            text("description").getOrElse(""),
            origin,
            version,
            api,
            texts("systems"),
            access,
            permissions.collect { case Right(permission) => permission }.toSet,
            texts("runs"),
            texts("needs"),
            Option(json.get("starts")).collect { case list: JsonArray =>
              list.asScala.toVector.collect { case parts: JsonArray =>
                parts.asScala.toVector.collect { case part if part.isJsonPrimitive => part.getAsString }
              }.collect { case kind +: parts if parts.nonEmpty => PluginStart(kind, parts) }
            }
          )
        }
      case _ => Some(Left(s"Plugin ${index + 1} in catalog.json must be an object."))

  /** Why this computer cannot use the entry, or None. */
  def unfit(entry: CatalogEntry, api: ApiVersion = ApiVersion.current, system: String = PluginSource.system)
    : Option[String] =
    entry.api.flatMap(ApiVersion.problem(_, api)).orElse(Option.when(
      entry.systems.nonEmpty && !entry.systems.contains(system)
    )(s"It works on ${entry.systems.mkString(", ")}, not on $system."))

  /** What the catalog shows for an entry, given the version of the plugin with this id that is installed. */
  def state(
    entry: CatalogEntry,
    installed: Option[String],
    api: ApiVersion = ApiVersion.current,
    system: String = PluginSource.system
  ): CatalogState =
    (installed, entry.version) match
      case (Some(have), Some(offered)) if newer(offered, have) =>
        unfit(entry, api, system).fold(CatalogState.UpdateAvailable(have, offered))(CatalogState.Unfit(_))
      case (Some(have), _) => CatalogState.Installed(have)
      case (None, _)       => unfit(entry, api, system).fold(CatalogState.Available)(CatalogState.Unfit(_))

  /** Whether version `a` is newer than `b`. Versions are three numbers; anything else is never newer. */
  def newer(a: String, b: String): Boolean =
    def numbers(version: String) = Option.when(version.matches(PluginFormat.versionPattern))(
      version.split('.').toVector.map(_.toLong)
    )
    (numbers(a), numbers(b)) match
      case (Some(x), Some(y)) => Ordering.Implicits.seqOrdering[Vector, Long].gt(x, y)
      case _                  => false
