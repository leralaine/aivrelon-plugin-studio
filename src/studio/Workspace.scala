package studio

import forge.{PluginBuild, PluginError, PluginLoader, PluginManifest, PluginProblem, PluginStore, PluginWriting}
import java.nio.file.*
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.util.zip.{ZipEntry, ZipOutputStream}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try, Using}

/** What a new plugin starts from. It is packed into the program. */
object Kit:
  private def resource(name: String): Array[Byte] =
    Using.resource(Option(getClass.getResourceAsStream("/" + name)).getOrElse(throw IllegalStateException("Missing " + name)))(_.readAllBytes())
  private lazy val files: Vector[String] = String(resource("files.txt"), "UTF-8").linesIterator.filter(_.nonEmpty).toVector
  /** Rules and format; Studio looks after them, neither the AI nor a package needs to touch them. */
  val rules: Set[String] = Set("AGENTS.md", "CLAUDE.md", "plugin.schema.json")
  def text(name: String): String = String(resource("kit/" + name), "UTF-8").replace("\r\n", "\n")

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

/** What stands under a name. A file that cannot be shown is never taken for one that is not there. */
enum FileState:
  case Absent
  case Hidden(reason: String)
  case Shown(text: String, bytes: Array[Byte])

/** The files of a plugin as they were when the AI was asked. Its answer is about these, whatever happens meanwhile. */
final class Snapshot(val space: Workspace, val files: Vector[(String, FileState)], others: Set[String] = Set.empty, val whole: Boolean = true,
                     /** Every file was looked at. */ complete: Boolean = true):
  private val states = files.toMap
  /** `others` were there too, but Studio shows them to nobody. */
  def state(name: String): FileState = states.getOrElse(name,
    if others(name) then FileState.Hidden("Studio leaves files in this place alone.")
    else if !complete && space.locate(name).exists(Files.exists(_, LinkOption.NOFOLLOW_LINKS)) then FileState.Hidden("Studio could not look at every file.")
    else FileState.Absent)
  /** What stood under this name when the AI was asked: None when it was not known, Some(None) for no file. */
  def expected(name: String): Option[Option[Array[Byte]]] = state(name) match
    case FileState.Absent => Some(None)
    case FileState.Shown(_, bytes) => Some(Some(bytes))
    case FileState.Hidden(_) => None
  /** The same files with a text that is still in the editor. A file that Studio cannot show has none. */
  def typed(name: String, text: String): Snapshot = Snapshot(space, files.map {
    case (`name`, FileState.Shown(_, before)) => name -> FileState.Shown(text, Workspace.encode(text, Some(before)))
    case other => other
  }, others, whole, complete)
  /** All that goes to the AI was there, exactly so, when this digest was made. */
  def within(digest: Map[String, String]): Boolean = files.forall {
    case (name, FileState.Shown(_, bytes)) => digest.get(name).contains(Workspace.hash(bytes))
    case _ => true
  }
  /** How much text the AI gets from these files. */
  def size: Long = files.collect { case (_, FileState.Shown(text, _)) => text.length.toLong }.sum
  /** The same files with the same contents are there now. */
  def still: Boolean =
    val now = space.snapshot.files
    files.map(_._1) == now.map(_._1) && files.zip(now).forall {
      case ((_, FileState.Shown(_, one)), (_, FileState.Shown(_, two))) => java.util.Arrays.equals(one, two)
      case ((_, one), (_, two)) => one == two
    }
  /** The file is not what the AI saw. */
  def changed(name: String): Boolean = space.locate(name).fold(_ => true, file => state(name) match
    case FileState.Absent => Files.exists(file, LinkOption.NOFOLLOW_LINKS)
    case FileState.Hidden(_) => true
    case FileState.Shown(_, bytes) => !Files.isRegularFile(file) || !Try(Files.readAllBytes(file)).toOption.exists(java.util.Arrays.equals(_, bytes)))
  /** What goes to disk for this text: the line ends stay as they were. */
  def bytes(name: String, text: String): Array[Byte] = state(name) match
    case FileState.Shown(_, before) => Workspace.encode(text, Some(before))
    case _ => Workspace.encode(text, None)

/** What a file was at one moment, for one that Studio does not show. Its content is not kept, only what tells it from another. */
final case class Print(size: Long, hash: String, /** These very bytes are a text that Studio would show. */ shown: Boolean)

/** One plugin being made: its folder and the files in it. */
final class Workspace(val folder: Path):
  import Workspace.*
  def manifest: Either[Vector[PluginProblem], PluginManifest] =
    Try(PluginManifest.read(folder)).getOrElse(Left(Vector(PluginProblem("", "The plugin folder cannot be read."))))
  def name: String = manifest.fold(_ => folder.getFileName.toString, _.name)

  /** Paths inside the folder with /, plugin.json first and the rules last. Hidden files are left out. */
  def files: Vector[String] = shown.sortBy(name => (name != PluginManifest.fileName, Kit.rules(name), name))
  private def shown: Vector[String] = walk(maxFiles, hidden)._1.map(_._1)

  /** At most `limit` files, and whether that was everything. Packages made earlier are not a part of the plugin and take
    * no place among them.
    */
  private def walk(limit: Int, left: String => Boolean): (Vector[(String, BasicFileAttributes)], Boolean) =
    var readable = true
    val found = mutable.ArrayBuffer.empty[(String, BasicFileAttributes)]
    if Files.isDirectory(folder) then Files.walkFileTree(folder, new SimpleFileVisitor[Path]:
      override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
        if dir != folder && left(dir.getFileName.toString) then FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE
      override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
        val name = file.getFileName.toString
        if info.isRegularFile && !left(name) && !packed(name) then found += folder.relativize(file).toString.replace('\\', '/') -> info
        // One more than the limit tells that there are more.
        if found.size > limit then FileVisitResult.TERMINATE else FileVisitResult.CONTINUE
      override def visitFileFailed(file: Path, error: java.io.IOException): FileVisitResult =
        // One that is surely gone by now is not missed. Where nobody may look, nobody knows.
        if !Files.notExists(file, LinkOption.NOFOLLOW_LINKS) then readable = false
        FileVisitResult.CONTINUE)
    (found.take(limit).toVector, readable && found.size <= limit)

  /** The file for this name, or the reason why it may not be touched. Mac and Windows take "agents.md" for "AGENTS.md":
    * a name that leads to a file written in another way is refused, so nothing gets around the names that are looked at.
    */
  def locate(name: String): Either[String, Path] = place(name).flatMap { target =>
    val steps = Iterator.iterate(target)(_.getParent).takeWhile(path => path != null && path != folder).toVector.reverse
    steps.find(path => Files.exists(path, LinkOption.NOFOLLOW_LINKS) && !listed(path.getParent)(path.getFileName.toString)) match
      case Some(other) => Left(s"\"$name\" differs only in capital letters or accents from a file that is already there.")
      case None => Right(target)
  }
  private def listed(dir: Path): Set[String] = Using.resource(Files.list(dir))(_.iterator().asScala.map(_.getFileName.toString).toSet)

  private def place(name: String): Either[String, Path] =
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

  def state(name: String): Either[String, FileState] = place(name).map { file =>
    if !Files.exists(file, LinkOption.NOFOLLOW_LINKS) then FileState.Absent
    else if !Files.isRegularFile(file) then FileState.Hidden("This is not a file.")
    else Try {
      if Files.size(file) > maxBytes then FileState.Hidden("This file is larger than 1 MB.")
      else
        val bytes = Files.readAllBytes(file)
        decode(bytes).fold(FileState.Hidden("This file is not text."))(FileState.Shown(_, bytes))
    }.getOrElse(FileState.Hidden("This file cannot be read."))
  }
  /** The file as it is, for comparing and for Undo; None when it is not there, cannot be read or is larger than any that
    * Studio shows.
    */
  def bytes(name: String): Option[Array[Byte]] = place(name).toOption.filter(Files.isRegularFile(_)).flatMap(file =>
    Try(Option.when(Files.size(file) <= maxBytes)(Files.readAllBytes(file))).toOption.flatten)
  /** The same for the thread that may wait. Reads the whole file, however large it may be, so not for the thread of the window. None when it is not there. */
  def print(name: String): Option[Print] = place(name).toOption.filter(Files.isRegularFile(_)).flatMap(file => Try(Workspace.print(file)).toOption)
  def read(name: String): Either[String, String] = state(name).flatMap {
    case FileState.Absent => Left(s"There is no file \"$name\".")
    case FileState.Hidden(reason) => Left(reason)
    case FileState.Shown(text, _) => Right(text)
  }
  /** Everything that the AI is told about. */
  def snapshot: Snapshot =
    val (listed, whole) = walk(maxFiles, hidden)
    val all = listed.map(_._1).sortBy(name => (name != PluginManifest.fileName, name))
    val (others, complete) = walk(maxStamped, _ => false)
    Snapshot(this, all.filterNot(Kit.rules(_)).map(name => name -> state(name).fold(FileState.Hidden(_), identity)),
      others.map(_._1).toSet -- all, whole, complete)

  /** Saves a text and returns what is on disk now. `expected` is what the person saw there last, None for no file: when
    * something else is there at the last moment, nothing is replaced.
    */
  def write(name: String, text: String, expected: Option[Array[Byte]]): Either[String, Array[Byte]] = locate(name).flatMap { file =>
    val bytes = encode(text, expected)
    // For a moment the file is not there: aivrelon waits for the end of it, and a Studio that ends there leaves a mark.
    Try(PluginWriting.default.during[Try[Unit]](folder, !_.failed.toOption.exists(_.isInstanceOf[Stranded]))(Try(replace(file, bytes, expected, folder))).get)
      .map(_ => bytes).toEither.left.map(error => s"Cannot save \"$name\": ${forge.InBackground.message(error)}")
  }
  /** Saves over whatever is there now. */
  def write(name: String, text: String): Either[String, Unit] = write(name, text, bytes(name)).map(_ => ())
  def delete(name: String, expected: Option[Array[Byte]]): Either[String, Unit] = locate(name).flatMap(file =>
    Try(expected.fold(guard(file, None))(erase(file, _, folder))).toEither.left.map(error => s"Cannot delete \"$name\": ${forge.InBackground.message(error)}"))
  /** For a file that Studio does not show. */
  def delete(name: String, expected: Print): Either[String, Unit] = locate(name).flatMap(file =>
    Try(erase(file, folder)(now => Workspace.print(now) == expected)).toEither.left.map(error => s"Cannot delete \"$name\": ${forge.InBackground.message(error)}"))

  /** Files that were moved aside and did not come back, because Studio ended at that moment. */
  def stranded: Vector[Path] = walk(maxStamped, _ => false)._1.map(_._1).filter(name => name.split('/').last.startsWith(beside) && name.endsWith(earlier)).map(folder.resolve(_))

  /** Changes whenever a file does, whoever changed it. It is about the files that aivrelon installs, hidden ones too. */
  def stamp: Stamp =
    val (files, whole) = walk(maxStamped, unwatched)
    val found = files.map((name, info) => (name, info.size, info.lastModifiedTime, String.valueOf(info.fileKey))).sortBy(_._1)
    if whole then found else found :+ endless
  /** What is inside those files, for a check: a program may write another content and put the old time back. Left: why
    * nobody knows whether it is the same.
    */
  def digest: Either[String, Map[String, String]] =
    val (files, whole) = walk(maxStamped, unwatched)
    if !whole && files.size == maxStamped then Left(s"there are more than $maxStamped files")
    else if !whole then Left("a file or a folder in the plugin cannot be read")
    else if files.map(_._2.size).sum > maxDigested then Left(s"the files are larger than ${maxDigested / 1024 / 1024} MB together")
    else
      val found = files.map((name, _) => name -> Try(hash(folder.resolve(name))))
      found.collectFirst { case (name, Failure(_)) => s"\"$name\" cannot be read" }.toLeft(found.collect { case (name, Success(hash)) => name -> hash }.toMap)
  /** Both at once. `deep` reads the files too. */
  def look(deep: Boolean): Look =
    val now = stamp
    val inside = Option.when(deep)(digest)
    Look(now, inside.flatMap(_.toOption), inside.flatMap(_.left.toOption))

  /** What aivrelon takes with Try and a package leaves out: a plugin that reads such a file works here and not for others.
    * The rules and what Studio notes for itself count only when a file of the plugin speaks of them, plugin.json too. Left:
    * not every file could be looked at.
    */
  def leftOut: Either[String, Vector[String]] =
    val (found, whole) = walk(maxStamped, unwatched)
    if !whole then Left(s"Studio cannot say what a package would leave out: the folder has more than $maxStamped files, or some of them cannot be read.")
    else
      val (ours, others) = found.map(_._1).partition(name => Kit.rules(name) || name == Porting.origin)
      val apart = others.filter(_.split('/').exists(hidden))
      // Every file that a package takes is searched, whatever it is and however large.
      val inside = found.map(_._1).filterNot(name => Kit.rules(name) || name == Porting.origin || apart.contains(name))
      Try(inside.flatMap { name =>
        try Workspace.named(folder.resolve(name), ours, name == PluginManifest.fileName)
        catch case error: java.io.IOException => throw IllegalStateException(s"Studio cannot say what a package would leave out: \"$name\" cannot be read. ${forge.InBackground.message(error)}")
      }.toSet).toEither.left.map(forge.InBackground.message).map(named => (apart ++ ours.filter(named)).sorted)

  /** One .aivplugin file without the rules and hidden files. It is installed once for practice, so a bad package never leaves Studio.
    * `agreed` is what the person knows to be left out.
    */
  def pack(target: Path, agreed: Option[Vector[String]] = None): Either[String, Unit] =
    manifest.left.map(_.mkString("\n")).flatMap { manifest =>
      // Made beside its place, so the finished file appears there at once and never half written.
      val temp = Files.createTempFile(target.toAbsolutePath.getParent, Workspace.beside, ".tmp")
      val practice = Files.createTempDirectory("aivrelon-pack-")
      try Try {
        val (listed, whole) = walk(maxFiles, hidden)
        val names = listed.map(_._1)
        agreed.foreach(known => leftOut.fold(reason => throw IllegalStateException(reason), identity).filterNot(known.toSet) match
          case Vector() => ()
          case more => throw IllegalStateException(s"These files came meanwhile, and a package leaves them out: ${more.mkString(", ")}. Look at them and pack again."))
        require(whole, s"The plugin has more than $maxFiles files, or some of them cannot be read.")
        val own = folder.toAbsolutePath.normalize
        // aivrelon builds this jar from the sources. One that lies here may be older than what was checked.
        val built = manifest.jar.filter(_ => PluginBuild.sources(folder).nonEmpty)
        def isBuilt(name: String) = built.exists(jar => plain(jar) == plain(name) &&
          // On a disk that tells "A" from "a" these are two files.
          (jar == name || !Files.exists(own.resolve(jar)) || Files.isSameFile(own.resolve(jar), own.resolve(name))))
        val inside = names.filterNot(name => Kit.rules(name) || isBuilt(name))
        if built.nonEmpty then
          val packed = inside.toSet
          PluginBuild.inputs(folder).map(file => folder.relativize(file).toString.replace('\\', '/'))
            .find(name => !packed(name) && !name.endsWith(".DS_Store")).foreach(name =>
              throw PluginError(Vector(PluginProblem("", s"The build takes \"$name\", but a package has no hidden files. Give it another name or move it out of \"src\"."))))
        require(!inside.exists(name => own.resolve(name) == target.toAbsolutePath.normalize), "This name belongs to a file of the plugin. Choose another one.")
        Using.resource(ZipOutputStream(Files.newOutputStream(temp))) { zip =>
          inside.foreach { name =>
            zip.putNextEntry(ZipEntry(name))
            Files.copy(folder.resolve(name), zip)
            zip.closeEntry()
          }
          // An aivrelon from before this rule builds only a jar that lies beside plugin.json, so this one goes along.
          built.filter(_.contains('/')).foreach { jar =>
            val fresh = practice.resolve("fresh.jar")
            PluginBuild.build(folder, fresh).left.foreach(problems => throw PluginError(problems))
            zip.putNextEntry(ZipEntry(jar))
            Files.copy(fresh, zip)
            zip.closeEntry()
          }
        }
        val prepared = PluginStore(practice.resolve("plugins"), null).prepare(temp)
        // Nothing of the plugin runs here: its class is only looked at.
        for jar <- prepared.manifest.jar; name <- prepared.manifest.entryClass do
          Using.resource(PluginLoader(manifest.id, prepared.dir.resolve(jar)))(PluginLoader.entry(_, name))
            .left.foreach(reason => throw PluginError(Vector(PluginProblem("class", reason))))
        Files.move(temp, target, StandardCopyOption.REPLACE_EXISTING)
        ()
      }.toEither.left.map(forge.InBackground.message)
      finally
        Try(Files.deleteIfExists(temp))
        Try(remove(practice)): Unit
    }

object Workspace:
  val maxFiles = 500
  val maxBytes: Long = 1024 * 1024
  private val maxStamped = 20000
  private val maxDigested = 64L * 1024 * 1024
  private val skipped = Set("node_modules", "__pycache__")
  private def hidden(name: String): Boolean = name.startsWith(".") || skipped(name)
  /** What aivrelon does not install, the files that Studio is writing at this moment included. */
  private def unwatched(name: String): Boolean = PluginStore.left(name)
  private val beside = ".aivrelon-studio-"

  /** The state of all files. Two of them are equal only when nothing was saved in between. */
  /** Which of these names stand in this file. plugin.json names the schema for the editor, and that does not count. */
  private def named(file: Path, names: Vector[String], manifest: Boolean): Vector[String] =
    // One sign for every byte, so a file of any kind can be searched.
    val plain = java.nio.charset.StandardCharsets.ISO_8859_1
    val wanted = names.map(name => name -> String(name.getBytes("UTF-8"), plain))
    if names.isEmpty then Vector.empty
    else if manifest then
      val text = String(Files.readAllBytes(file), plain).replaceAll("\"\\$schema\"\\s*:\\s*\"[^\"]*\"", "")
      wanted.filter((_, bytes) => text.contains(bytes)).map(_._1)
    else
      val longest = wanted.map(_._2.length).max
      Using.resource(Files.newInputStream(file)) { in =>
        // The end of one piece goes along with the next: a name may lie across both.
        Iterator.continually(in.readNBytes(1024 * 1024)).takeWhile(_.nonEmpty).map(String(_, plain))
          .scanLeft("")((before, piece) => before.takeRight(longest) + piece)
          .foldLeft(Set.empty[String])((all, text) => all ++ wanted.filter((_, bytes) => text.contains(bytes)).map(_._1)).toVector
      }
  type Stamp = Vector[(String, Long, FileTime, String)]
  private val endless = ("", -1L, FileTime.fromMillis(0), "")
  /** The files as they were at one moment; without `digest` nobody read them. */
  final case class Look(stamp: Stamp, digest: Option[Map[String, String]], /** Why they could not be read. */ unknown: Option[String] = None):
    def differs(later: Look): Boolean = stamp != later.stamp || digest.nonEmpty && later.digest.nonEmpty && digest != later.digest
    /** Both were read whole, and they are the same: only this proves that a result is still about these files. */
    def proves(later: Look): Boolean = stamp == later.stamp && digest.nonEmpty && digest == later.digest
  /** Every file was looked at. Otherwise nobody can say that nothing has changed. */
  def whole(stamp: Stamp): Boolean = !stamp.lastOption.contains(endless)
  private[studio] def hash(bytes: Array[Byte]): String =
    java.util.HexFormat.of.formatHex(java.security.MessageDigest.getInstance("SHA-256").digest(bytes))
  private def hash(file: Path): String =
    val digest = java.security.MessageDigest.getInstance("SHA-256")
    Using.resource(Files.newInputStream(file)) { in =>
      val buffer = new Array[Byte](64 * 1024)
      Iterator.continually(in.read(buffer)).takeWhile(_ >= 0).foreach(digest.update(buffer, 0, _))
    }
    java.util.HexFormat.of.formatHex(digest.digest)
  private def print(file: Path): Print =
    // A small one is read once: what is told about it and its digest are about the same bytes.
    if Files.size(file) > maxBytes then Print(Files.size(file), hash(file), false)
    else
      val bytes = Files.readAllBytes(file)
      Print(bytes.length, hash(bytes), bytes.length <= maxBytes && decode(bytes).nonEmpty)
  /** A finished plugin that lies among the files. */
  def packed(name: String): Boolean = PluginStore.packed(name)
  /** Names that a disk of Mac or Windows takes for the same one. */
  def plain(name: String): String = java.text.Normalizer.normalize(name, java.text.Normalizer.Form.NFC).toLowerCase(java.util.Locale.ROOT)

  private def decode(bytes: Array[Byte]): Option[String] = Try(java.nio.charset.StandardCharsets.UTF_8.newDecoder()
    .decode(java.nio.ByteBuffer.wrap(bytes)).toString.replace("\r\n", "\n")).toOption
  /** A file whose lines all end the Windows way keeps that. */
  def encode(text: String, before: Option[Array[Byte]]): Array[Byte] =
    val old = before.fold("")(String(_, "UTF-8"))
    val windows = old.contains("\r\n") && !old.replace("\r\n", "").contains('\n')
    (if windows then text.replace("\r\n", "\n").replace("\n", "\r\n") else text).getBytes("UTF-8")
  /** Lines of this file end in more than one way, so saving it gives all of them the same end. */
  def mixed(bytes: Array[Byte]): Boolean =
    val text = String(bytes, "UTF-8")
    text.contains("\r\n") && text.replace("\r\n", "").contains('\n')
  /** Throws when the file is not what the person saw. */
  def guard(file: Path, expected: Option[Array[Byte]]): Unit =
    val same = expected match
      case None => !Files.exists(file, LinkOption.NOFOLLOW_LINKS)
      case Some(bytes) => Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) && Files.size(file) == bytes.length && java.util.Arrays.equals(Files.readAllBytes(file), bytes)
    if !same then throw IllegalStateException("Another program changed it at this very moment, so nothing was replaced. Look at the file and try again.")
  private def moved: Nothing = throw IllegalStateException("Another program changed the folder at this very moment, so nothing was touched. Look at it and try again.")
  /** This file really lies in `root`. Between the look at the path and the work another program may have put a link in place
    * of a folder; a file of our own that is there already shows where the path leads.
    */
  private def stays(file: Path, root: Path): Unit =
    val wanted = root.toRealPath().resolve(root.toAbsolutePath.normalize.relativize(file.toAbsolutePath.normalize).toString)
    if plain(file.toRealPath().toString) != plain(wanted.toString) then moved
  /** Only the file that was `expected` gives way: it is moved aside, looked at there and deleted when the new one is in its
    * place. So nothing that another program writes at this very moment is lost. `root` is the folder that the file must not
    * leave.
    */
  def replace(file: Path, bytes: Array[Byte], expected: Option[Array[Byte]], root: Path): Unit =
    Files.createDirectories(file.getParent)
    val temp = Files.createTempFile(file.getParent, beside, ".tmp")
    try
      stays(temp, root)
      Files.write(temp, bytes)
      if Files.exists(file) && !forge.PlatformTools.windows then Files.setPosixFilePermissions(temp, Files.getPosixFilePermissions(file))
      guard(file, expected)
      if expected.isEmpty then publish(temp, file)
      else aside(file, root)(old => java.util.Arrays.equals(Files.readAllBytes(old), expected.get)) { old =>
        publish(temp, file)
        Try(Files.deleteIfExists(old)): Unit
      }
    finally Try(Files.deleteIfExists(temp)): Unit
  def erase(file: Path, expected: Array[Byte], root: Path): Unit =
    guard(file, Some(expected))
    erase(file, root)(now => Files.size(now) == expected.length && java.util.Arrays.equals(Files.readAllBytes(now), expected))
  /** A file could not return to its place. */
  final class Stranded(message: String, cause: Throwable) extends IllegalStateException(message, cause)
  private def erase(file: Path, root: Path)(same: Path => Boolean): Unit = aside(file, root)(same)(Files.delete)
  /** The file is moved aside first and looked at there: what gives way is exactly what was looked at. */
  private def aside(file: Path, root: Path)(same: Path => Boolean)(work: Path => Unit): Unit =
    val old = file.resolveSibling(beside + java.util.UUID.randomUUID + earlier)
    Files.move(file, old)
    var known = false
    val problem = Try {
      stays(old, root)
      if !same(old) then moved
      known = true
      work(old)
    }.failed.toOption
    problem.foreach { error =>
      if Try(publish(old, file)).isFailure then
        // Another program has written there meanwhile. What it replaced is what was expected, so nothing is lost.
        if known && Files.exists(file, LinkOption.NOFOLLOW_LINKS) && Try(Files.deleteIfExists(old)).isSuccess then moved
        throw Stranded(s"${forge.InBackground.message(error)} The earlier file is in $old", error)
      throw error
    }
  private val earlier = "-earlier.tmp"
  /** Gives the file its name and never replaces another one: a move alone would do that on Mac and Linux when it came at
    * the same moment.
    */
  private def publish(temp: Path, file: Path): Unit =
    if forge.PlatformTools.windows then Files.move(temp, file): Unit
    else
      val linked = try { Files.createLink(file, temp); true } catch
        case error: FileAlreadyExistsException => throw error
        // Not every disk can give a file two names.
        case _: UnsupportedOperationException | _: java.io.IOException => false
      if linked then Files.delete(temp) else Files.move(temp, file): Unit

  def home: Path = Path.of(System.getProperty("user.home"), "aivrelon-plugins")
  /** One whose plugin.json was lost by a save that did not end has to be found too: only there is said where its copy is. */
  def isPlugin(dir: Path): Boolean = Files.isRegularFile(dir.resolve(PluginManifest.fileName)) || Files.isDirectory(dir) && Saving.broken(Workspace(dir))
  def list(root: Path): Vector[Path] =
    if !Files.isDirectory(root) then Vector.empty
    else Using.resource(Files.list(root))(_.iterator().asScala.toVector)
      .filter(dir => !dir.getFileName.toString.startsWith(".") && Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) && isPlugin(dir)).sortBy(_.getFileName.toString)

  /** The folder that a new plugin with this id gets now. */
  def free(root: Path, id: String): Path =
    (Iterator(id) ++ Iterator.from(2).map(number => s"$id-$number")).map(root.resolve).find(!Files.exists(_, LinkOption.NOFOLLOW_LINKS)).get
  /** Fills a new folder and shows it only when it is complete. */
  def create(root: Path, id: String)(fill: Path => Unit): Workspace =
    Files.createDirectories(root)
    val temp = Files.createTempDirectory(root, ".new-")
    try
      fill(temp)
      // Before the folder gets its name: what can fail must not fail after that.
      if !forge.PlatformTools.windows then Files.setPosixFilePermissions(temp, attribute.PosixFilePermissions.fromString("rwxr-xr-x"))
      val folder = free(root, id)
      Files.move(temp, folder)
      Workspace(folder)
    catch case scala.util.control.NonFatal(error) =>
      if Try(remove(temp)).isFailure then throw IllegalStateException(forge.InBackground.message(error) + "\nAn unfinished folder stayed here:\n" + temp, error)
      throw error

  private def remove(dir: Path): Unit =
    if Files.exists(dir) then Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse).foreach(Files.deleteIfExists(_))
