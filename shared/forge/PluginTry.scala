package forge

import java.nio.file.{Files, LinkOption, Path, StandardCopyOption}
import java.time.Instant
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** How Plugin Studio hands a plugin to aivrelon: a small file with the path of the plugin folder.
  * aivrelon takes the file away, checks the plugin like any other and asks the user before it first runs.
  */
final class PluginTry(home: Path):
  private val requests = home.resolve("try")
  private val location = home.resolve("app")

  def request(id: String, folder: Path): Unit =
    Files.createDirectories(requests)
    write(requests.resolve(id), folder.toAbsolutePath.normalize.toString)

  /** aivrelon has not taken the request yet. */
  def waiting(id: String): Boolean = Files.exists(requests.resolve(id))

  /** Folders to try, each once. Requests older than ten minutes are forgotten: nobody is waiting for them. */
  def take(now: Instant = Instant.now()): Vector[Path] =
    if !Files.isDirectory(requests, LinkOption.NOFOLLOW_LINKS) then Vector.empty
    else
      Using.resource(Files.list(requests))(_.iterator().asScala.toVector)
        .filter(file => !file.getFileName.toString.startsWith(".") && Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS)).sorted
        .flatMap { file =>
          Try {
            val fresh = Files.getLastModifiedTime(file).toInstant.isAfter(now.minusSeconds(600)) && Files.size(file) <= 4096
            val text = if fresh then Files.readString(file).trim else ""
            Files.delete(file)
            Path.of(text)
          }.toOption.filter(folder => folder.isAbsolute && Files.isDirectory(folder))
        }

  /** aivrelon notes where it is installed, so that Plugin Studio can open it. */
  def installedAt(program: Path): Unit =
    if !app.contains(program) then
      Files.createDirectories(home)
      write(location, program.toString)
  def app: Option[Path] = Try(Path.of(Files.readString(location).trim)).toOption.filter(path => path.isAbsolute && Files.isRegularFile(path))

  private def write(file: Path, text: String): Unit =
    val temp = Files.createTempFile(file.getParent, ".", ".tmp")
    Files.writeString(temp, text)
    Files.move(temp, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)

object PluginTry:
  def default: PluginTry = PluginTry(PluginStore.defaultRoot.getParent)
