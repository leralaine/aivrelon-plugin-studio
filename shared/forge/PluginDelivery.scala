package forge

import java.nio.file.{Files, Path}
import scala.util.Try

/** What the catalog needs from the network. Tests give their own, so no test goes to GitHub. */
trait CatalogNetwork:
  /** The text of catalog.json on `main`. */
  def catalog(): String

  /** Downloads `url` into `file`; more than `limit` bytes is a failure. */
  def download(url: String, file: Path, limit: Long): Unit

  /** Unpacks a repository at `ref` into `into/code` and returns the commit when GitHub names it. */
  def archive(repository: String, ref: String, into: Path): Option[String]

object CatalogNetwork:
  val github: CatalogNetwork = new CatalogNetwork:
    def catalog(): String = PluginRepositories.catalogText()
    def download(url: String, file: Path, limit: Long): Unit =
      // The parser refuses other addresses already; the download refuses them again.
      PluginCatalog.packageUrlProblem(url).foreach(problem => throw RepositoryError(problem))
      PluginRepositories.download(url, file, limit)
    def archive(repository: String, ref: String, into: Path): Option[String] =
      PluginRepositories.fetchArchive(repository, ref, into)

/** One thing that a plugin starts. `kind`: "main" and "class" start by themselves, "run" when the user calls it. */
case class PluginStart(kind: String, parts: Vector[String]):
  def words: String = kind match
    case "main" =>
      val program = Option.when(parts.size == 1)(PluginScript.programs(parts.head).headOption).flatten
      PluginScript.shown(program.toVector ++ parts) + " (by itself, in the folder of the plugin)"
    case "class" =>
      s"the class ${parts.head} of ${PluginScript.shown(parts.tail)} (by itself, inside aivrelon with full access)"
    case _ => PluginScript.shown(parts)

/** Brings a plugin of the catalog from its package or its folder: download, digest, package, plugin.json, API, system,
  * and whether the plugin asks for no more than the catalog showed the user. Nothing is installed here: the caller
  * hands the folder to `PluginStore.prepare` and `install`, so a failure at any step leaves the installed version as it
  * was.
  */
object PluginDelivery:

  /** What a plugin needs on the computer besides aivrelon, in words for the user. The same on every system. */
  def needs(manifest: PluginManifest): Vector[String] =
    val interpreter = manifest.main.toVector.flatMap { main =>
      manifest.runtime.headOption.orElse(main.split('.').last.toLowerCase match
        case "py"                 => Some("Python 3")
        case "js" | "mjs" | "cjs" => Some("Node.js")
        case "rb"                 => Some("Ruby")
        case "sh"                 => Some("sh")
        case _                    => None)
    }
    (interpreter ++ manifest.commands.collect { case PluginCommand(_, _, _, _, PluginAction.Run(command)) =>
      command.headOption
    }.flatten).distinct

  /** Everything that a plugin starts, argument by argument and with what starts it: for the decision whether the user
    * agreed to it already. A command that the user calls is another thing than the same program that starts by itself.
    */
  def starts(manifest: PluginManifest): Vector[PluginStart] =
    (manifest.commands.collect { case PluginCommand(_, _, _, _, PluginAction.Run(command)) =>
      PluginStart("run", command)
    } ++ manifest.main.map(main => PluginStart("main", manifest.runtime :+ main)) ++
      manifest.entryClass.map(name => PluginStart("class", Vector(name) ++ manifest.jar))).distinct

  /** An older catalog does not say what a plugin starts, and this one starts something that the installed one does not:
    * nobody has agreed to that yet, whatever the question before the download said.
    */
  def unsaid(entry: CatalogEntry, manifest: PluginManifest, installed: Option[PluginManifest]): Boolean =
    val known = installed.toVector.flatMap(starts)
    entry.starts.isEmpty && starts(manifest).exists(!known.contains(_))

  /** The programs the commands of a plugin start, as the user will see them. */
  def runs(manifest: PluginManifest): Vector[String] =
    manifest.commands.collect { case PluginCommand(_, _, _, _, PluginAction.Run(command)) => command.mkString(" ") }
      .distinct

  /** What in `manifest` goes beyond what the catalog entry promised. Empty when the package is what the user saw. */
  def beyond(entry: CatalogEntry, manifest: PluginManifest): Vector[String] =
    Vector(
      Option.when(manifest.id != entry.id)(s"The package is the plugin \"${manifest.id}\", not \"${entry.id}\"."),
      entry.version.filter(_ != manifest.version).map(version =>
        s"The package has version ${manifest.version}, the catalog says $version."
      ),
      Option.when(manifest.level.ordinal > entry.access.ordinal)(
        s"The plugin is \"${manifest.level.title}\", the catalog says \"${entry.access.title}\"."
      )
    ).flatten ++
      PluginPermission.values.filter(p => manifest.permissions(p) && !entry.permissions(p)).map(p =>
        s"The plugin asks to ${p.meaning.toLowerCase}, which the catalog does not say."
      ) ++
      runs(manifest).filterNot(entry.runs.contains).map(command =>
        s"The plugin runs \"$command\", which the catalog does not say."
      ) ++
      // An older catalog does not say this.
      entry.starts.toVector.flatMap(said => starts(manifest).filterNot(said.contains)).map(start =>
        s"The plugin starts ${start.words}, which the catalog does not say."
      ) ++
      needs(manifest).filterNot(entry.needs.contains).map(program =>
        s"The plugin needs $program, which the catalog does not say."
      )

  /** What a download brings that aivrelon does not believe: records (only aivrelon writes them) and the jar of a plugin
    * with sources, which is built from them on install, so full access always runs what its sources say.
    */
  def clean(folder: Path): Unit =
    Files.deleteIfExists(folder.resolve(PluginSource.recordFile))
    Files.deleteIfExists(folder.resolve(".package.json"))
    if PluginBuild.sources(folder).nonEmpty then
      PluginManifest.read(folder).toOption.flatMap(_.jar).foreach { jar =>
        val file = folder.resolve(jar).normalize
        if file.startsWith(folder) then Files.deleteIfExists(file)
      }

  /** Downloads and checks the plugin of `entry` into `into` (an empty folder of the caller). Returns the plugin folder,
    * with the record of where it came from written into it.
    */
  def fetch(entry: CatalogEntry, network: CatalogNetwork, into: Path, system: String = PluginSource.system)
    : Either[Vector[String], Path] =
    val fetched: Either[Vector[String], (Path, SourceRecord)] = PluginCatalog.unfit(entry, system = system) match
      case Some(reason) => Left(Vector(reason))
      case None         =>
        entry.source match
          case CatalogOrigin.Repository(_, _) => Left(Vector("This plugin comes from a repository, not the catalog."))
          case CatalogOrigin.Package(url, sha, size) =>
            val archive = into.resolve("plugin" + Packages.extension)
            val folder = into.resolve("plugin")
            Try(network.download(url, archive, size)).toEither.left.map(error =>
              Vector("The package cannot be downloaded: " + InBackground.message(error))
            ).flatMap(_ => Packages.read(archive, Some(sha), folder).left.map(Vector(_))).flatMap { found =>
              Files.deleteIfExists(archive)
              val wrong = Vector(
                Option.when(found.kind != "plugin")(s"The package is a ${found.kind}, not a plugin."),
                Option.when(found.id != entry.id)(s"The package is \"${found.id}\", not \"${entry.id}\"."),
                entry.version.filter(_ != found.version).map(v => s"The package has version ${found.version}, not $v."),
                ApiVersion.problem(found.api),
                Option.when(!found.supports(system))(s"It works on ${found.systems.mkString(", ")}, not on $system.")
              ).flatten
              if wrong.nonEmpty then Left(wrong)
              else Right(folder -> SourceRecord(url, found.version, PluginSource.catalogMethod, None, Some(sha)))
            }
          case CatalogOrigin.Folder(repository, ref, path) =>
            Try(network.archive(repository, ref, into)).toEither.left.map(error =>
              Vector("The repository cannot be downloaded: " + InBackground.message(error))
            ).flatMap { commit =>
              val code = into.resolve("code").toAbsolutePath.normalize
              val folder = code.resolve(path).normalize
              if !folder.startsWith(code) || folder == code ||
                !Files.isDirectory(folder, java.nio.file.LinkOption.NOFOLLOW_LINKS)
              then Left(Vector(s"The repository has no folder \"$path\" at $ref."))
              else Right(folder -> SourceRecord(repository, s"$ref:$path", PluginSource.catalogMethod, commit, None))
            }
    fetched.flatMap { (folder, record) =>
      clean(folder)
      val report = PluginCheck.manifest(folder)
      if !report.ok then Left(report.lines)
      else
        PluginManifest.read(folder).left.map(_.map(_.toString)).flatMap { manifest =>
          val more = beyond(entry, manifest)
          // The plugin's own list of systems counts too, as for a repository (PluginRepositories.finish).
          val elsewhere = manifest.source.filterNot(_.supports(system)).map(source =>
            s"This plugin works on ${source.platforms.mkString(", ")}, not on $system."
          )
          if elsewhere.nonEmpty then Left(elsewhere.toVector)
          else if more.nonEmpty then Left("The download is not what the catalog says:" +: more)
          else
            PluginSource.writeRecord(folder, record)
            Right(folder)
        }
    }
