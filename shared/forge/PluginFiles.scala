package forge

import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** What aivrelon installed of a plugin, file by file. A plugin may keep its own data in its folder, so this list tells
  * the two apart: the data stay when a new version comes, and a program that somebody else put there does not run under
  * the permission that the user gave to another one. The list lies in the folder of the plugin and moves with it.
  */
final case class PluginFiles(
  /** Every file was put there by an installation. Otherwise some of them may be data of the plugin. */
  whole: Boolean,
  /** Different for every installation. */
  generation: String,
  files: Map[String, String]
)

object PluginFiles:
  val name = ".aivrelon-installed"

  /** Data of the plugin that the new version has a file of its own for. */
  val aside = ".old-data"

  def read(folder: Path): Option[PluginFiles] = Try {
    val lines = Files.readAllLines(folder.resolve(name)).asScala.toVector
    val Array(kind, generation) = lines.head.split(" ", 2): @unchecked
    PluginFiles(
      kind == "whole",
      generation,
      lines.tail.filter(_.nonEmpty).map(line =>
        java.net.URLDecoder.decode(line.drop(65), "UTF-8") -> line.take(64)
      ).toMap
    )
  }.toOption

  /** Lists what is in the folder now. Returns the seal: it tells whether the list itself is still the same. */
  def write(folder: Path, whole: Boolean): String =
    val lines = walk(folder).map((path, file) => s"${digest(file)} ${java.net.URLEncoder.encode(path, "UTF-8")}")
    val text = (s"${if whole then "whole" else "adopted"} ${java.util.UUID.randomUUID}" +: lines).mkString("\n")
    val temp = Files.createTempFile(folder, ".aivrelon-", ".tmp")
    try
      Files.writeString(temp, text)
      Files.move(temp, folder.resolve(name), StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    finally Files.deleteIfExists(temp)
    digest(folder.resolve(name))

  /** The programs of the plugin are those that were there when the user agreed. Its data may change. */
  def intact(folder: Path, manifest: PluginManifest, seal: String): Boolean =
    Try(digest(folder.resolve(name))).toOption.contains(seal) && read(folder).exists(
      _.files.filter((path, _) => code(path) || manifest.main.contains(path) || manifest.jar.contains(path)).forall(
        (path, was) => Try(known(folder.resolve(path))).toOption.contains(was)
      )
    )

  /** Brings the data of the plugin from the installed folder into the new one, before anything is replaced. Nothing of
    * the old folder changes, so it can return as it was.
    */
  def keep(old: Path, next: Path): Unit = if Files.isDirectory(old, LinkOption.NOFOLLOW_LINKS) then
    // Of a version without a full list nobody knows which files were data.
    val before = read(old).filter(_.whole).fold(Map.empty[String, String])(_.files)
    walk(old, links = true).foreach { (path, file) =>
      val link = Files.isSymbolicLink(file)
      val now = if link then "link" else digest(file)
      val target = next.resolve(path)
      val theirs = Files.exists(target, LinkOption.NOFOLLOW_LINKS)
      val program = code(path) && (before.contains(path) || before.isEmpty)
      if !before.get(path).contains(now) && !program then
        if !theirs && Try(bring(file, target)).isSuccess then ()
        else if theirs && !link && Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) && digest(target) == now then
          ()
        // The author did not touch this file, the plugin did.
        else if theirs && before.contains(path) && Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) &&
          digest(target) == before(path)
        then
          Files.delete(target)
          bring(file, target)
        else spare(next.resolve(aside).resolve(path), file, now)
    }

  @scala.annotation.tailrec
  private def spare(wanted: Path, file: Path, now: String, count: Int = 1): Unit =
    val place = if count == 1 then wanted else wanted.resolveSibling(s"${wanted.getFileName}-$count")
    if !Files.exists(place, LinkOption.NOFOLLOW_LINKS) then bring(file, place)
    else if !Try(digest(place)).toOption.contains(now) then spare(wanted, file, now, count + 1)

  /** The same file under a second name costs nothing, however large it is. Both folders never live at the same time. */
  private def bring(file: Path, target: Path): Unit =
    Files.createDirectories(target.getParent)
    if Files.isSymbolicLink(file) || Try(Files.createLink(target, file)).isFailure then
      Files.copy(file, target, StandardCopyOption.COPY_ATTRIBUTES, LinkOption.NOFOLLOW_LINKS)
    ()

  /** What a computer runs, by the name of the file. */
  private def code(path: String): Boolean =
    path == PluginManifest.fileName ||
      runs(path.split('/').last.split('.').drop(1).lastOption.getOrElse("").toLowerCase(java.util.Locale.ROOT))
  private val runs = Set(
    "py",
    "pyw",
    "js",
    "mjs",
    "cjs",
    "ts",
    "mts",
    "cts",
    "rb",
    "sh",
    "bash",
    "zsh",
    "fish",
    "pl",
    "php",
    "lua",
    "bat",
    "cmd",
    "ps1",
    "jar",
    "class",
    "exe",
    "dll",
    "so",
    "dylib",
    "node",
    "wasm"
  )

  private def walk(folder: Path, links: Boolean = false): Vector[(String, Path)] =
    val found = Vector.newBuilder[(String, Path)]
    Files.walkFileTree(
      folder,
      new SimpleFileVisitor[Path]:
        // What Python makes of its files by itself is neither data nor a part of the plugin.
        override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
          if dir.getFileName.toString == "__pycache__" then FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
        override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
          if file.getFileName.toString != name && (info.isRegularFile || links && info.isSymbolicLink) then
            found += folder.relativize(file).toString.replace('\\', '/') -> file
          FileVisitResult.CONTINUE
    )
    found.result().sortBy(_._1)

  private def digest(file: Path): String =
    val sum = java.security.MessageDigest.getInstance("SHA-256")
    val buffer = new Array[Byte](64 * 1024)
    Using.resource(Files.newInputStream(file, LinkOption.NOFOLLOW_LINKS)) { input =>
      Iterator.continually(input.read(buffer)).takeWhile(_ >= 0).foreach(sum.update(buffer, 0, _))
    }
    sum.digest().map(byte => f"${byte & 0xff}%02x").mkString

  /** The list of plugins is read often, and most files are as they were. */
  private val seen = ConcurrentHashMap[Path, (String, String)]()
  private def known(file: Path): String =
    val info = Files.readAttributes(file, classOf[BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
    val stamp = s"${info.lastModifiedTime} ${info.size} ${info.fileKey}"
    Option(seen.get(file)).filter(_._1 == stamp).fold {
      val now = digest(file)
      seen.put(file, stamp -> now)
      now
    }(_._2)
