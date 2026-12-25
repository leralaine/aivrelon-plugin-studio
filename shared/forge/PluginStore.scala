package forge

import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
import java.util.prefs.Preferences
import java.util.zip.ZipInputStream
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}
import scala.util.control.NonFatal

enum PluginState:
  case On, Off
  /** New, or changed so that it asks for more than the user agreed to. */
  case NeedsApproval
  case Broken(problems: Vector[PluginProblem])

case class InstalledPlugin(folder: String, dir: Path, manifest: Option[PluginManifest], state: PluginState)

/** A checked copy that waits for the user's answer. */
final class PreparedPlugin private[forge] (val manifest: PluginManifest, val replaces: Option[PluginManifest], private[forge] val dir: Path)

final class PluginError(val problems: Vector[PluginProblem]) extends Exception(problems.mkString("\n"))

/** Plugins on disk, one folder each, and what the user allowed them. */
final class PluginStore(val root: Path, prefs: Preferences):
  import PluginStore.*

  def list: Vector[InstalledPlugin] = synchronized {
    if !Files.isDirectory(root) then Vector.empty
    else
      Using.resource(Files.list(root))(_.iterator().asScala.toVector)
        .filter(dir => Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) && !dir.getFileName.toString.startsWith("."))
        .map(load).sortBy(plugin => plugin.manifest.fold(plugin.folder)(_.name).toLowerCase)
  }

  /** Finishes what an interrupted installation left behind. */
  def recover(): Unit = synchronized {
    if Files.isDirectory(root) then
      Using.resource(Files.list(root))(_.iterator().asScala.toVector).foreach { dir =>
        val name = dir.getFileName.toString
        val target = root.resolve(name.stripPrefix(".old-"))
        val day = java.time.Instant.now().minusSeconds(24 * 60 * 60)
        Try {
          if name.startsWith(".old-") then if Files.exists(target) then delete(dir) else Files.move(dir, target)
          // A fresh copy may belong to another window that is waiting for an answer.
          else if name.startsWith(".new-") && Files.getLastModifiedTime(dir).toInstant.isBefore(day) then delete(dir)
        }
      }
  }

  private def load(dir: Path): InstalledPlugin =
    val folder = dir.getFileName.toString
    val found = Try(PluginManifest.read(dir)).getOrElse(Left(Vector(PluginProblem("", "The plugin folder cannot be read.")))) match
      case Right(manifest) if manifest.id != folder =>
        Left(Vector(PluginProblem("id", s"The folder is called \"$folder\", but the plugin is \"${manifest.id}\". Give both the same name.")))
      case other => other
    found match
      case Left(problems) => InstalledPlugin(folder, dir, None, PluginState.Broken(problems))
      case Right(manifest) =>
        val state = consent(manifest.id) match
          case Some(consent) if consent.covers(manifest) => if consent.on then PluginState.On else PluginState.Off
          case _ => PluginState.NeedsApproval
        InstalledPlugin(folder, dir, Some(manifest), state)

  /** Copies a folder or an .aivplugin file beside the installed plugins and checks the copy. Nothing changes until `install`. */
  def prepare(source: Path): PreparedPlugin = synchronized {
    Files.createDirectories(root)
    val staging = Files.createTempDirectory(root, ".new-")
    try
      if Files.isDirectory(source) then copyFolder(source.toRealPath(), staging)
      else if Files.isRegularFile(source) then unpack(source, staging)
      else fail("The file no longer exists.")
      val dir = contents(staging)
      val manifest = PluginManifest.read(dir).fold(problems => throw PluginError(problems), identity)
      // Files from an archive are all new, so only a missing jar is built there.
      manifest.jar.foreach(PluginBuild.update(dir, _, fresh = Files.isDirectory(source)).left.foreach(problems => throw PluginError(problems)))
      PreparedPlugin(manifest, PluginManifest.read(root.resolve(manifest.id)).toOption, dir)
    catch case NonFatal(error) =>
      delete(staging)
      throw error
  }

  /** The user agreed: puts the copy in place. The previous version returns if this fails. */
  def install(plugin: PreparedPlugin): Unit = synchronized {
    val target = root.resolve(plugin.manifest.id)
    val previous = root.resolve(".old-" + plugin.manifest.id)
    try
      if !Files.isDirectory(plugin.dir) then fail("The prepared copy is gone. Install the plugin again.")
      delete(previous)
      val replacing = Files.exists(target, LinkOption.NOFOLLOW_LINKS)
      if replacing then Files.move(target, previous)
      try Files.move(plugin.dir, target)
      catch case NonFatal(error) =>
        if replacing then Files.move(previous, target)
        throw error
      approve(plugin.manifest)
      Try(delete(previous))
    finally discard(plugin)
  }

  def discard(plugin: PreparedPlugin): Unit = synchronized {
    val staging = root.relativize(plugin.dir).getName(0)
    if staging.toString.startsWith(".new-") then delete(root.resolve(staging))
  }

  /** Remembers what the user agreed to and turns the plugin on. */
  def approve(manifest: PluginManifest): Unit = save(manifest.id, Consent(true, manifest.level, manifest.permissions))

  /** Whether the user already agreed to everything that this version asks for. */
  def agreed(manifest: PluginManifest): Boolean = consent(manifest.id).exists(_.covers(manifest))

  def turn(id: String, on: Boolean): Unit = consent(id).foreach(found => save(id, found.copy(on = on)))

  def remove(plugin: InstalledPlugin): Unit = synchronized {
    require(plugin.dir.getParent == root, "Not a plugin folder")
    delete(plugin.dir)
    answers.remove(key(plugin.folder))
    answers.flush()
  }

  private def answers: Preferences = prefs.node("plugins")
  private def key(id: String): String = id.take(Preferences.MAX_KEY_LENGTH)
  private def save(id: String, consent: Consent): Unit =
    answers.put(key(id), Seq(if consent.on then "on" else "off", consent.level.toString, consent.permissions.map(_.key).toVector.sorted.mkString(",")).mkString("|"))
    answers.flush()
  private def consent(id: String): Option[Consent] = answers.get(key(id), "").split("\\|", -1) match
    case Array(on, level, permissions) =>
      PluginLevel.values.find(_.toString == level).map(level =>
        Consent(on == "on", level, PluginPermission.values.filter(p => permissions.split(",").contains(p.key)).toSet))
    case _ => None

object PluginStore:
  private val maxFiles = 5000
  private val maxBytes = 200L * 1024 * 1024
  private val skipped = Set(".git", ".DS_Store", "__MACOSX")

  def defaultRoot: Path = Path.of(System.getProperty("user.home"), ".aivrelon", "plugins")

  private case class Consent(on: Boolean, level: PluginLevel, permissions: Set[PluginPermission]):
    def covers(manifest: PluginManifest): Boolean = manifest.permissions.subsetOf(permissions) && manifest.level.ordinal <= level.ordinal

  private def fail(message: String): Nothing = throw PluginError(Vector(PluginProblem("", message)))

  private final class Budget:
    private var files = 0
    private var bytes = 0L
    def file(): Unit =
      files += 1
      if files > maxFiles then fail(s"The plugin has more than $maxFiles files.")
    def add(count: Long): Unit =
      bytes += count
      if bytes > maxBytes then fail("The plugin is larger than 200 MB.")

  private def copyFolder(source: Path, target: Path): Unit =
    val installed = target.getParent.toRealPath()
    if installed.startsWith(source) || source.startsWith(installed) then
      fail("Choose the original plugin folder, not the folder where aivrelon keeps installed plugins.")
    if !Files.isRegularFile(source.resolve(PluginManifest.fileName)) then fail("There is no plugin.json in this folder.")
    val budget = Budget()
    Files.walkFileTree(source, new SimpleFileVisitor[Path]:
      override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
        if dir != source && skipped(dir.getFileName.toString) then FileVisitResult.SKIP_SUBTREE
        else
          Files.createDirectories(target.resolve(source.relativize(dir).toString))
          FileVisitResult.CONTINUE
      override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
        if !skipped(file.getFileName.toString) then
          if !info.isRegularFile then fail(s"\"${source.relativize(file)}\" is a link. Replace it with the real file.")
          budget.file()
          budget.add(info.size)
          Files.copy(file, target.resolve(source.relativize(file).toString), StandardCopyOption.COPY_ATTRIBUTES)
        FileVisitResult.CONTINUE
    )
    ()

  /** Everything is written as plain files, so a link inside an archive never becomes a link on disk. */
  private def unpack(archive: Path, target: Path): Unit =
    val budget = Budget()
    val buffer = new Array[Byte](64 * 1024)
    var entries = 0
    try Using.resource(ZipInputStream(Files.newInputStream(archive))) { zip =>
      Iterator.continually(zip.getNextEntry).takeWhile(_ != null).foreach { entry =>
        entries += 1
        budget.file()
        val name = entry.getName
        val parts = name.stripSuffix("/").split("/", -1).toVector
        if name.contains("\\") || name.contains(":") || name.contains(0.toChar) || parts.exists(part => part.isEmpty || part == "." || part == "..") then
          fail(s"The file contains an unsafe path: \"${name.take(80)}\".")
        if !parts.exists(skipped) then
          val file = target.resolve(name).normalize()
          if !file.startsWith(target) then fail(s"The file contains an unsafe path: \"${name.take(80)}\".")
          if entry.isDirectory then Files.createDirectories(file)
          else
            Files.createDirectories(file.getParent)
            Using.resource(Files.newOutputStream(file, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)) { out =>
              Iterator.continually(zip.read(buffer)).takeWhile(_ >= 0).foreach { count =>
                budget.add(count)
                out.write(buffer, 0, count)
              }
            }
      }
    }
    catch
      case error: java.util.zip.ZipException => fail("The file is damaged: " + error.getMessage)
      case _: java.io.EOFException => fail("The file is damaged: it ends too early.")
      case error: FileAlreadyExistsException => fail(s"The file contains \"${target.relativize(Path.of(error.getFile))}\" twice.")
    if entries == 0 then fail("This is not an .aivplugin file.")

  /** Archives made in Finder or Explorer often hold one folder with everything inside. */
  private def contents(dir: Path): Path =
    if Files.exists(dir.resolve(PluginManifest.fileName)) then dir
    else Using.resource(Files.list(dir))(_.iterator().asScala.toVector) match
      case Vector(only) if Files.isDirectory(only) => only
      case _ => dir

  private def delete(path: Path): Unit =
    if Files.exists(path, LinkOption.NOFOLLOW_LINKS) then
      Files.walkFileTree(path, new SimpleFileVisitor[Path]:
        override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
          if PlatformTools.windows then Try(Files.setAttribute(file, "dos:readonly", false))
          Files.delete(file)
          FileVisitResult.CONTINUE
        override def postVisitDirectory(dir: Path, error: java.io.IOException): FileVisitResult =
          if error != null then throw error
          Files.delete(dir)
          FileVisitResult.CONTINUE
      )
    ()
