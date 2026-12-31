package forge

import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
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
  /** As they were installed. */
  files: Map[String, String],
  /** Programs that were changed later and that the user agreed to as they were then. */
  agreed: Map[String, String] = Map.empty
)

object PluginFiles:
  val name = ".aivrelon-installed"

  /** Data of the plugin that the new version has a file of its own for, and programs that did not come with it. */
  val aside = ".old-data"

  def read(folder: Path): Option[PluginFiles] = Try {
    val lines = Files.readAllLines(folder.resolve(name)).asScala.toVector
    val Array(kind, generation) = lines.head.split(" ", 2): @unchecked
    def parse(part: Vector[String]) =
      part.filter(_.nonEmpty).map(line =>
        java.net.URLDecoder.decode(line.drop(65), "UTF-8") -> line.take(64).trim
      ).toMap
    val (files, agreed) = lines.tail.span(_.nonEmpty)
    PluginFiles(kind == "whole", generation, parse(files), parse(agreed))
  }.toOption

  /** What is in the folder now, without what was put aside. */
  def scan(folder: Path): Map[String, String] =
    walk(folder).filterNot((path, _) => putAside(path)).map((path, file) => path -> digest(file)).toMap

  /** Writes the list. Returns the seal: it tells whether the list itself is still the same. */
  def record(
    folder: Path,
    files: Map[String, String],
    whole: Boolean = true,
    agreed: Map[String, String] = Map.empty
  ): String =
    def lines(part: Map[String, String]) =
      part.toVector.sorted.map((path, sum) => s"${sum.padTo(64, ' ')} ${java.net.URLEncoder.encode(path, "UTF-8")}")
    val head = s"${if whole then "whole" else "adopted"} ${java.util.UUID.randomUUID}"
    val text = ((head +: lines(files)) ++ ("" +: lines(agreed))).mkString("\n")
    val temp = Files.createTempFile(folder, ".aivrelon-", ".tmp")
    try
      Files.writeString(temp, text)
      Files.move(temp, folder.resolve(name), StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    finally Files.deleteIfExists(temp)
    digest(folder.resolve(name))

  /** The list as it lies on the disk, to put it back. */
  def saved(folder: Path): Option[Array[Byte]] = Try(Files.readAllBytes(folder.resolve(name))).toOption
  def restore(folder: Path, list: Option[Array[Byte]]): Unit =
    list match
      case Some(bytes) => Files.write(folder.resolve(name), bytes)
      case None        => Files.deleteIfExists(folder.resolve(name))
    ()

  /** Nobody knows what came with the plugin and what it made since: the list begins with what is there. */
  def adopt(folder: Path): String = record(folder, scan(folder), whole = false)

  /** The user agreed to the programs as they are now. What was installed stays known, so what differs from it is still
    * nothing that the next version may throw away.
    */
  def agree(folder: Path, manifest: PluginManifest): String = read(folder).fold(adopt(folder)) { was =>
    record(
      folder,
      was.files,
      was.whole,
      all(folder, manifest).filter((path, sum) => !was.files.get(path).contains(sum))
    )
  }

  /** The programs of the plugin are those that were there when the user agreed. Its data may change. The files are read
    * every time: a time and a size can be put back.
    */
  def intact(folder: Path, manifest: PluginManifest, seal: String): Boolean =
    sealedBy(folder, seal) && read(folder).exists { was =>
      programs(folder, manifest).forall((path, now) => was.agreed.get(path).orElse(was.files.get(path)).contains(now))
    }

  /** The list itself is the one that aivrelon wrote. */
  def sealedBy(folder: Path, seal: String): Boolean = Try(digest(folder.resolve(name))).toOption.contains(seal)

  private def all(folder: Path, manifest: PluginManifest): Map[String, String] =
    programs(folder, manifest) ++ strangers(folder, manifest).map(path => path -> print(folder.resolve(path)))

  /** One word for the programs as they are at this moment, those that somebody added included. */
  def look(folder: Path, manifest: PluginManifest): String =
    java.util.UUID.nameUUIDFromBytes(all(folder, manifest).toVector.sorted.mkString("\n").getBytes("UTF-8"))
      .toString

  /** The programs that this list and plugin.json know, with what they hold now; "-" for one that is gone. */
  private def programs(folder: Path, manifest: PluginManifest): Map[String, String] =
    val known = read(folder).fold(walk(folder).map(_._1).filterNot(putAside))(was =>
      (was.files.keySet ++ was.agreed.keySet).toVector
    )
    val starts = entries(manifest)
    (known.filter(path => code(path) || starts(path)) ++ starts).distinct.map(path =>
      path -> print(folder.resolve(path))
    ).toMap

  /** Programs beside the one that starts which came neither with the plugin nor were there when the user agreed. A
    * plugin may have written them itself, so they do not switch it off, but the user can see them.
    */
  def strangers(folder: Path, manifest: PluginManifest): Vector[String] =
    read(folder).filter(_.whole).toVector.flatMap { was =>
      entries(manifest).filter(_ != PluginManifest.fileName).map(path => folder.resolve(path).getParent).toVector
        .distinct.filter(Files.isDirectory(_)).flatMap(beside =>
          // Where nobody can look, nobody finds a program to run either.
          Try(Using.resource(Files.list(beside))(_.iterator().asScala.toVector)).getOrElse(Vector.empty)
        ).filter(Files.isRegularFile(_)).map(file => folder.relativize(file).toString.replace('\\', '/'))
        .filter(path => code(path) && !was.files.contains(path) && !was.agreed.contains(path)).sorted
    }

  /** What lies aside from the versions before. */
  def spared(folder: Path): Vector[String] =
    val place = folder.resolve(aside)
    if Files.isDirectory(place, LinkOption.NOFOLLOW_LINKS) then walk(place, links = true).map(_._1) else Vector.empty

  /** The same with what each of them holds, so a question about them is about exactly these. */
  def sparedNow(folder: Path): Map[String, String] =
    spared(folder).map(path => path -> print(folder.resolve(aside).resolve(path))).toMap

  /** Brings the data of the plugin from the installed folder into the new one, before anything is replaced. Nothing of
    * the old folder changes, so it can return as it was. Of its programs nothing comes to a place where it would run:
    * one that did not come with the version before, or was changed since, is put aside. `manifests` are the old and the
    * new one: what they start is a program, whatever it is called.
    */
  def keep(old: Path, next: Path, manifests: Vector[PluginManifest]): Unit =
    if Files.isDirectory(old, LinkOption.NOFOLLOW_LINKS) then
      // Of a version without a full list nobody knows which files were data.
      val before = read(old).filter(_.whole).fold(Map.empty[String, String])(_.files)
      val starts = manifests.flatMap(entries).toSet
      walk(old, links = true).filterNot((path, _) => records(path)).foreach { (path, file) =>
        val link = Files.isSymbolicLink(file)
        val now = if link then "link" else digest(file)
        val target = next.resolve(path)
        val theirs = Files.exists(target, LinkOption.NOFOLLOW_LINKS)
        def same = theirs && !link && Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) && digest(target) == now
        val put = next.resolve(aside).resolve(path)
        if putAside(path) then spare(room(next, target), file, now)
        else if before.get(path).contains(now) || same then ()
        else if code(path) || starts(path) then
          // Without a full list nobody knows whether the program itself is still what was installed, so it is kept too.
          spare(room(next, put), file, now)
        else if !theirs && Try(bring(file, target)).isSuccess then ()
        // The author did not touch this file, the plugin did.
        else if theirs && before.contains(path) && Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) &&
          digest(target) == before(path)
        then
          Files.delete(target)
          bring(file, target)
        else spare(room(next, put), file, now)
      }

  /** The wanted place, or one beside it where a file stands in the way of a folder. */
  private def room(root: Path, wanted: Path): Path =
    val parts = root.relativize(wanted).iterator.asScala.toVector.map(_.toString)
    parts.init.foldLeft(root) { (folder, part) =>
      Iterator.from(1).map(count => folder.resolve(if count == 1 then part else s"$part-$count")).find(place =>
        !Files.exists(place, LinkOption.NOFOLLOW_LINKS) || Files.isDirectory(place, LinkOption.NOFOLLOW_LINKS)
      ).get
    }.resolve(parts.last)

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

  private def putAside(path: String): Boolean = path.startsWith(aside + "/")

  /** Where the version before came from says nothing about the next one. */
  private val records = Set(PluginSource.recordFile, ".package.json")

  /** What plugin.json starts, and plugin.json itself. */
  private def entries(manifest: PluginManifest): Set[String] = (manifest.main ++ manifest.jar).flatMap(path =>
    Try(Path.of(path).normalize.toString.replace('\\', '/')).toOption
  ).toSet + PluginManifest.fileName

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
    "wasm",
    "pyc",
    "pyd"
  )

  private def walk(folder: Path, links: Boolean = false): Vector[(String, Path)] =
    val found = Vector.newBuilder[(String, Path)]
    Files.walkFileTree(
      folder,
      new SimpleFileVisitor[Path]:
        // What Python makes of its files by itself is neither data nor a part of the plugin, and is never installed.
        override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
          if dir.getFileName.toString == "__pycache__" then FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
        override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
          if file.getFileName.toString != name && (info.isRegularFile || links && info.isSymbolicLink) then
            found += folder.relativize(file).toString.replace('\\', '/') -> file
          FileVisitResult.CONTINUE
    )
    found.result().sortBy(_._1)

  /** What a program holds, "-" for one that is gone or that nobody can read. A link is the place that it leads to and
    * what lies there: aivrelon installs none, but somebody may put one there and it would run.
    */
  private def print(file: Path): String = Try {
    if !Files.isSymbolicLink(file) then digest(file)
    else
      val there = if Files.isRegularFile(file) then digest(file.toRealPath()) else "-"
      hex(java.security.MessageDigest.getInstance("SHA-256")
        .digest(s"link ${Files.readSymbolicLink(file)} $there".getBytes("UTF-8")))
  }.getOrElse("-")
  private def hex(bytes: Array[Byte]): String = bytes.map(byte => f"${byte & 0xff}%02x").mkString
  private def digest(file: Path): String =
    val sum = java.security.MessageDigest.getInstance("SHA-256")
    val buffer = new Array[Byte](64 * 1024)
    Using.resource(Files.newInputStream(file, LinkOption.NOFOLLOW_LINKS)) { input =>
      Iterator.continually(input.read(buffer)).takeWhile(_ >= 0).foreach(sum.update(buffer, 0, _))
    }
    hex(sum.digest())
