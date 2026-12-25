package studio

import forge.{PluginManifest, PluginProblem, PluginStore}
import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
import java.util.zip.{ZipEntry, ZipOutputStream}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** What a new plugin starts from. It is packed into the program. */
object Kit:
  private def resource(name: String): Array[Byte] =
    Using.resource(Option(getClass.getResourceAsStream("/" + name)).getOrElse(throw IllegalStateException("Missing " + name)))(_.readAllBytes())
  private lazy val files: Vector[String] = String(resource("files.txt"), "UTF-8").linesIterator.filter(_.nonEmpty).toVector
  /** Rules and format; Studio looks after them, neither the AI nor a package needs to touch them. */
  val rules: Set[String] = Set("AGENTS.md", "CLAUDE.md", "plugin.schema.json")
  def text(name: String): String = String(resource("kit/" + name), "UTF-8")

  case class Example(id: String, name: String, description: String, level: String)
  lazy val examples: Vector[Example] = files.filter(_.matches("examples/[^/]+/plugin.json")).flatMap { path =>
    PluginManifest.parse(String(resource(path), "UTF-8")).toOption.map(m => Example(path.split("/")(1), m.name, m.description, m.level.title))
  }.sortBy(example => (Vector("Simple", "Script").indexOf(example.level) match { case -1 => 9; case place => place }, example.name))

  private def copy(prefix: String, folder: Path, keep: String => Boolean): Unit =
    files.filter(_.startsWith(prefix)).map(path => path -> path.stripPrefix(prefix)).filter((_, name) => keep(name)).foreach { (path, name) =>
      val target = folder.resolve(name)
      Files.createDirectories(target.getParent)
      Files.write(target, resource(path))
    }
  def addRules(folder: Path): Unit = copy("kit/", folder, rules)
  def addStarter(folder: Path): Unit = copy("kit/", folder, _ != "PORTING.md")
  def addExample(id: String, folder: Path): Unit =
    copy(s"examples/$id/", folder, _ => true)
    addRules(folder)

/** One plugin being made: its folder and the files in it. */
final class Workspace(val folder: Path):
  import Workspace.*
  def manifest: Either[Vector[PluginProblem], PluginManifest] =
    Try(PluginManifest.read(folder)).getOrElse(Left(Vector(PluginProblem("", "The plugin folder cannot be read."))))
  def name: String = manifest.fold(_ => folder.getFileName.toString, _.name)

  /** Paths inside the folder with /, plugin.json first and the rules last. Hidden files are left out. */
  def files: Vector[String] =
    val found = mutable.ArrayBuffer.empty[String]
    if Files.isDirectory(folder) then Files.walkFileTree(folder, new SimpleFileVisitor[Path]:
      override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
        if dir != folder && (dir.getFileName.toString.startsWith(".") || skipped(dir.getFileName.toString)) then FileVisitResult.SKIP_SUBTREE
        else FileVisitResult.CONTINUE
      override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
        if info.isRegularFile && !file.getFileName.toString.startsWith(".") then found += folder.relativize(file).toString.replace('\\', '/')
        if found.size >= maxFiles then FileVisitResult.TERMINATE else FileVisitResult.CONTINUE
      override def visitFileFailed(file: Path, error: java.io.IOException): FileVisitResult = FileVisitResult.CONTINUE)
    found.toVector.sortBy(name => (name != PluginManifest.fileName, Kit.rules(name), name))

  /** The file for this name, or the reason why it may not be touched. */
  def locate(name: String): Either[String, Path] =
    val parts = name.split("/", -1).toVector
    if name.isBlank || name.length > 200 || name.exists(char => char < ' ' || "\\:*?\"<>|".contains(char)) ||
      parts.exists(part => part.isEmpty || part.startsWith(".") || part.endsWith(".") || part.endsWith(" ")) then
      Left(s"\"${name.take(80)}\" is not a safe file name.")
    else
      val target = folder.resolve(name).normalize()
      // A link inside the folder could lead anywhere, so no part of the path may be one.
      val steps = Iterator.iterate(target)(_.getParent).takeWhile(path => path != null && path != folder).toVector
      if !target.startsWith(folder) || steps.exists(Files.isSymbolicLink(_)) then Left(s"\"$name\" is outside the plugin folder.")
      else Right(target)

  def read(name: String): Either[String, String] = locate(name).flatMap { file =>
    if !Files.isRegularFile(file) then Left(s"There is no file \"$name\".")
    else if Files.size(file) > maxBytes then Left("This file is larger than 1 MB.")
    else Try(Files.readString(file)).toEither.left.map(_ => "This file is not text.").map(_.replace("\r\n", "\n"))
  }
  def write(name: String, text: String): Either[String, Unit] = locate(name).flatMap { file =>
    Try {
      Files.createDirectories(file.getParent)
      val temp = Files.createTempFile(file.getParent, ".", ".tmp")
      try
        Files.writeString(temp, text)
        if Files.exists(file) && !forge.PlatformTools.windows then Files.setPosixFilePermissions(temp, Files.getPosixFilePermissions(file))
        Files.move(temp, file, StandardCopyOption.REPLACE_EXISTING)
      finally Files.deleteIfExists(temp)
      ()
    }.toEither.left.map(error => s"Cannot save \"$name\": ${error.getMessage}")
  }
  def delete(name: String): Either[String, Unit] = locate(name).flatMap(file =>
    Try { Files.deleteIfExists(file); () }.toEither.left.map(error => s"Cannot delete \"$name\": ${error.getMessage}"))

  /** Changes whenever a file does, whoever changed it. */
  def stamp: Int = files.map(name => (name, Try(Files.getLastModifiedTime(folder.resolve(name)).toMillis).getOrElse(0L))).hashCode

  /** One .aivplugin file without the rules and hidden files. It is installed once for practice, so a bad package never leaves Studio. */
  def pack(target: Path): Either[String, Unit] =
    manifest.left.map(_.mkString("\n")).flatMap { _ =>
      val temp = Files.createTempFile("aivrelon-pack-", ".aivplugin")
      val practice = Files.createTempDirectory("aivrelon-pack-")
      try Try {
        val names = files
        require(names.size < maxFiles, s"The plugin has $maxFiles files or more.")
        Using.resource(ZipOutputStream(Files.newOutputStream(temp))) { zip =>
          names.filterNot(Kit.rules).foreach { name =>
            zip.putNextEntry(ZipEntry(name))
            Files.copy(folder.resolve(name), zip)
            zip.closeEntry()
          }
        }
        PluginStore(practice, null).prepare(temp)
        Files.move(temp, target, StandardCopyOption.REPLACE_EXISTING)
        ()
      }.toEither.left.map(forge.InBackground.message)
      finally
        Files.deleteIfExists(temp)
        remove(practice)
    }

object Workspace:
  val maxFiles = 500
  val maxBytes: Long = 1024 * 1024
  private val skipped = Set("node_modules", "__pycache__")

  def home: Path = Path.of(System.getProperty("user.home"), "aivrelon-plugins")
  def list(root: Path): Vector[Path] =
    if !Files.isDirectory(root) then Vector.empty
    else Using.resource(Files.list(root))(_.iterator().asScala.toVector)
      .filter(dir => Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) && Files.isRegularFile(dir.resolve(PluginManifest.fileName))).sortBy(_.getFileName.toString)

  /** Fills a new folder and shows it only when it is complete. */
  def create(root: Path, id: String)(fill: Path => Unit): Workspace =
    Files.createDirectories(root)
    val temp = Files.createTempDirectory(root, ".new-")
    try
      fill(temp)
      val names = Iterator(id) ++ Iterator.from(2).map(number => s"$id-$number")
      val folder = names.map(root.resolve).find(!Files.exists(_, LinkOption.NOFOLLOW_LINKS)).get
      Files.move(temp, folder)
      if !forge.PlatformTools.windows then Files.setPosixFilePermissions(folder, attribute.PosixFilePermissions.fromString("rwxr-xr-x"))
      Workspace(folder)
    catch case scala.util.control.NonFatal(error) =>
      remove(temp)
      throw error

  private def remove(dir: Path): Unit =
    if Files.exists(dir) then Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse).foreach(Files.deleteIfExists(_))
