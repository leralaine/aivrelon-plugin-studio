package forge

import java.io.IOException
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.*
import java.time.Duration
import java.util.zip.ZipInputStream
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** A plugin that cannot be taken from its repository. The message is for the user. */
final class RepositoryError(message: String) extends Exception(message)

/** Gets a plugin from its GitHub repository, checks it and builds it. See specs/aivrelon-24. */
object PluginRepositories:
  private val maxBytes = 200L * 1024 * 1024
  private val maxFiles = 5000
  private val http =
    HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).connectTimeout(Duration.ofSeconds(20)).build()
  private val commitPattern = "[0-9a-f]{40}".r

  /** The repository the user asked for must be the one plugin.json names. */
  def checkRepository(manifest: PluginManifest, asked: String): Either[Vector[PluginProblem], Unit] =
    val named = manifest.source.flatMap(source => PluginSource.normalize(source.repository))
    val wanted = PluginSource.normalize(asked)
    if named.isDefined && named == wanted then Right(())
    else
      Left(Vector(PluginProblem(
        "source.repository",
        s"plugin.json names ${named.getOrElse("no repository")}, not ${wanted.getOrElse(asked.trim)}."
      )))

  /** Checks the code of a repository and builds it, as its source block says. Nothing else in the repository runs. */
  def finish(dir: Path, manifest: PluginManifest, system: String): Either[Vector[PluginProblem], Unit] =
    manifest.source match
      case None => Left(Vector(PluginProblem("source", "This plugin has no source block.")))
      case Some(source) if !source.supports(system) =>
        Left(Vector(PluginProblem(
          "source.platforms",
          s"This plugin works on ${source.platforms.mkString(", ")}, not on $system."
        )))
      case Some(source) =>
        source.build match
          case "none"  => Right(())
          case "javac" =>
            manifest.jar match
              case None => Left(Vector(PluginProblem("jar", "Name the jar that the Java files in \"src\" become.")))
              case Some(_) if PluginBuild.sources(dir).isEmpty =>
                Left(Vector(PluginProblem("src", "There are no Java files in \"src\".")))
              // Built from the sources every time, so a jar that came with the repository is never trusted.
              case Some(jar) => PluginBuild.build(dir, dir.resolve(jar))
          case other => Left(Vector(PluginProblem("source.build", s"Unknown build \"$other\".")))

  /** Unpacks a GitHub archive into `target`, without its top folder. A path that leaves `target` stops the unpacking.
    */
  def unpack(archive: Path, target: Path): Either[String, Unit] =
    Try {
      val root = target.toAbsolutePath.normalize()
      var files = 0
      var bytes = 0L
      Using.resource(ZipInputStream(Files.newInputStream(archive))) { zip =>
        var entry = zip.getNextEntry
        while entry != null do
          val name = entry.getName.replace('\\', '/')
          val inner = name.indexOf('/') match
            case -1 => ""
            case at => name.substring(at + 1)
          if inner.nonEmpty && !entry.isDirectory then
            files += 1
            if files > maxFiles then throw RepositoryError("The repository has more than 5000 files.")
            val file = root.resolve(inner).normalize()
            if inner.startsWith("/") || !file.startsWith(root) then
              throw RepositoryError(s"The archive has a file outside the plugin folder: $name")
            Files.createDirectories(file.getParent)
            bytes += copy(zip, file, maxBytes - bytes)
          entry = zip.getNextEntry
      }
    }.toEither.left.map(_.getMessage).map(_ => ())

  /** Writes at most `left` bytes and stops at the first byte more. */
  private[forge] def copy(from: java.io.InputStream, file: Path, left: Long): Long =
    Using.resource(Files.newOutputStream(file)) { out =>
      val buffer = new Array[Byte](65536)
      var written = 0L
      var count = from.read(buffer)
      while count >= 0 do
        written += count
        if written > left then throw RepositoryError("The repository is larger than 200 MB.")
        out.write(buffer, 0, count)
        count = from.read(buffer)
      written
    }

  /** Downloads the archive of a repository into `into/code`. Returns the commit GitHub names for the ref, when it
    * answers.
    */
  def fetchArchive(repository: String, ref: String, into: Path): Option[String] =
    val url = PluginSource.archiveUrl(repository, ref).fold(message => throw RepositoryError(message), identity)
    val zip = into.resolve("archive.zip")
    val request = HttpRequest.newBuilder(URI.create(url)).timeout(Duration.ofMinutes(3)).header(
      "User-Agent",
      "aivrelon"
    ).GET().build()
    val response = http.send(request, HttpResponse.BodyHandlers.ofInputStream())
    Using.resource(response.body) { body =>
      if response.statusCode != 200 then
        throw RepositoryError(s"GitHub answered ${response.statusCode}. Check the repository and the ref.")
      copy(body, zip, maxBytes)
    }
    val code = into.resolve("code")
    Files.createDirectories(code)
    unpack(zip, code).left.foreach(message => throw RepositoryError(message))
    Files.delete(zip)
    commitOf(repository, ref)

  /** The commit that a ref points to, as GitHub reports it. None when GitHub does not answer. */
  private def commitOf(repository: String, ref: String): Option[String] =
    PluginSource.parseRepository(repository).flatMap { (owner, name) =>
      Try {
        val request = HttpRequest.newBuilder(URI.create(s"https://api.github.com/repos/$owner/$name/commits/$ref"))
          .timeout(Duration.ofSeconds(30)).header(
            "Accept",
            "application/vnd.github+json"
          ).header("User-Agent", "aivrelon").GET().build()
        val response = http.send(request, HttpResponse.BodyHandlers.ofString())
        Option.when(
          response.statusCode == 200
        )(com.google.gson.JsonParser.parseString(response.body).getAsJsonObject.get("sha").getAsString)
      }.toOption.flatten.filter(commitPattern.matches)
    }

  /** Clones the repository into `into/code`. A commit as the ref is checked out after the clone. */
  def fetchGit(repository: String, ref: String, into: Path): Option[String] =
    val (owner, name) =
      PluginSource.parseRepository(repository).getOrElse(throw RepositoryError("Not a GitHub repository."))
    val url = s"https://github.com/$owner/$name.git"
    val code = into.resolve("code")
    val pinned = commitPattern.matches(ref)
    git(cloneCommand(url, ref, pinned, code))
    if pinned then git(Seq("git", "-C", code.toString, "checkout", "--quiet", ref))
    val commit = git(Seq("git", "-C", code.toString, "rev-parse", "HEAD")).trim
    deleteTree(code.resolve(".git"))
    Option.when(commitPattern.matches(commit))(commit)

  /** Links are checked out as plain files: a link of a repository could lead the build or the record to any file. */
  private[forge] def cloneCommand(url: String, ref: String, pinned: Boolean, code: Path): Seq[String] =
    Seq("git", "clone", "--quiet", "-c", "core.symlinks=false") ++
      (if pinned then Nil else Seq("--depth", "1", "--branch", ref)) ++ Seq(url, code.toString)

  private[forge] def git(command: Seq[String], minutes: Int = 3): String =
    val process = Try {
      val builder = Processes.builder(command*).redirectErrorStream(true)
      builder.environment().put("GIT_TERMINAL_PROMPT", "0")
      builder.start()
    }.recover { case _: IOException =>
      throw RepositoryError("git is not installed. Install git, or choose the archive.")
    }.get
    val output = java.util.concurrent.CompletableFuture[String]()
    Threads.io(() =>
      output.complete(Try(Using.resource(process.getInputStream)(stream =>
        String(stream.readNBytes(1 << 20), "UTF-8")
      )).getOrElse(""))
      ()
    )
    if !process.waitFor(minutes.toLong, java.util.concurrent.TimeUnit.MINUTES) then
      process.descendants().forEach(child => { child.destroyForcibly(); () })
      process.destroyForcibly()
      throw RepositoryError("git took too long to answer.")
    val said = Try(output.get(10, java.util.concurrent.TimeUnit.SECONDS)).getOrElse("")
    if process.exitValue != 0 then throw RepositoryError("git failed: " + said.linesIterator.take(3).mkString(" "))
    said

  /** The catalog from the main repository. Without a network the last saved copy is used, and the answer says so. */
  def catalog(cache: Path, network: CatalogNetwork = CatalogNetwork.github): Either[String, CatalogList] =
    Problems.ignore("The catalog is read without its cache")(Files.createDirectories(cache.getParent))
    Try(network.catalog()).toOption.flatMap(text =>
      PluginCatalog.parse(text).toOption.map(list => {
        Problems.ignore("The catalog is read without its cache")(Files.writeString(cache, text)); list
      })
    ).orElse(Try(Files.readString(cache)).toOption.flatMap(text =>
      PluginCatalog.parse(text).toOption.map(_.copy(saved = true))
    )).toRight("The catalog is not available. Check the network.")

  /** The saved copy of the catalog, without the network. */
  def savedCatalog(cache: Path): Option[CatalogList] =
    Try(Files.readString(cache)).toOption.flatMap(text => PluginCatalog.parse(text).toOption.map(_.copy(saved = true)))

  /** Downloads `url` into `file`, at most `limit` bytes. */
  private[forge] def download(url: String, file: Path, limit: Long): Unit =
    val request =
      HttpRequest.newBuilder(URI.create(url)).timeout(Duration.ofMinutes(3)).header("User-Agent", "aivrelon")
        .GET().build()
    val response = http.send(request, HttpResponse.BodyHandlers.ofInputStream())
    Using.resource(response.body) { body =>
      if response.statusCode != 200 then throw RepositoryError(s"GitHub answered ${response.statusCode}.")
      Using.resource(Files.newOutputStream(file)) { out =>
        val buffer = new Array[Byte](65536)
        var written = 0L
        var count = body.read(buffer)
        while count >= 0 do
          written += count
          if written > limit then throw RepositoryError("The download is larger than the catalog says.")
          out.write(buffer, 0, count)
          count = body.read(buffer)
      }
    }

  /** The text of the catalog on `main`. */
  private[forge] def catalogText(): String =
    val request = HttpRequest.newBuilder(URI.create(PluginCatalog.address)).timeout(Duration.ofSeconds(30))
      .header("User-Agent", "aivrelon").GET().build()
    val response = http.send(request, HttpResponse.BodyHandlers.ofString())
    if response.statusCode != 200 then throw RepositoryError(s"GitHub answered ${response.statusCode}.")
    response.body

  def deleteTree(path: Path): Unit =
    if Files.exists(path, LinkOption.NOFOLLOW_LINKS) then
      Using.resource(Files.walk(path))(_.iterator().asScala.toVector.reverse).foreach(file =>
        Try(Files.deleteIfExists(file))
      )
