package studio

import java.nio.file.*
import java.nio.file.attribute.PosixFilePermission
import java.util.Arrays
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try, Using}
import forge.{InBackground, PluginStore, PluginWriting}

/** Writes several files of a plugin, all or none, and remembers their exact bytes for Undo. */
object Saving:
  /** One file that was written or deleted. None means that there is no file. `folders` were made for it. */
  final class Step(val name: String, val before: Option[Array[Byte]], val after: Option[Array[Byte]], private[Saving] val folders: Vector[Path],
                   /** The folder in the place of this file and those in it, by what the disk calls them. */ private[Saving] val way: Vector[(Path, AnyRef)]):
    /** Empty folders that gave way to this file. */
    private[Saving] val cleared = Cleared()
    /** The folders that were really made, by what the disk calls them: one that somebody made later is another one. */
    private[Saving] var made = Vector.empty[(Path, AnyRef)]

  /** Nothing was saved, unless `lost` names files that could not be put back. `left` are empty folders that stayed. */
  case class Trouble(reason: String, lost: Vector[String] = Vector.empty, kept: Option[Path] = None, left: Vector[String] = Vector.empty,
                     /** Folders that gave way and could not be put back. */ gone: Vector[String] = Vector.empty):
    def headline: String = if lost.nonEmpty then "Some files could not be put back" else if gone.nonEmpty then "Some folders could not be put back" else "Nothing was saved"
    def text: String =
      (if lost.isEmpty then reason
       else reason + "\n\nThese files are not as they were:\n" + lost.map("•  " + _).mkString("\n") +
         kept.fold("\nTheir earlier contents could not be written anywhere.")(folder => s"\nTheir earlier contents are in:\n$folder")) +
        (if gone.isEmpty then "" else "\n\nThese folders were empty and could not be made again:\n" + gone.map("•  " + _).mkString("\n")) +
        (if left.isEmpty then "" else "\n\nThese new folders are empty and could not be removed:\n" + left.map("•  " + _).mkString("\n"))

  /** The disk. Tests make it fail. */
  trait Disk:
    def write(in: Workspace, file: Path, bytes: Array[Byte], expected: Option[Array[Byte]]): Unit = Workspace.replace(file, bytes, expected, in.folder)
    def delete(in: Workspace, file: Path, expected: Array[Byte]): Unit = Workspace.erase(file, expected, in.folder)
    def remove(folder: Path): Unit = Files.delete(folder)
    /** Fails when something is there already. */
    def make(folder: Path): Unit = { Files.createDirectory(folder); () }
  object Disk extends Disk

  /** A place in the plugin, written as in plugin.json on every computer. */
  private def placed(space: Workspace, path: Path): String = space.folder.relativize(path).toString.replace('\\', '/')
  def same(a: Option[Array[Byte]], b: Option[Array[Byte]]): Boolean = (a, b) match
    case (Some(one), Some(two)) => Arrays.equals(one, two)
    case (one, two) => one.isEmpty && two.isEmpty

  /** Folders that gave way to a file, the outer one first, as they were. */
  private final class Cleared:
    private val gone = mutable.ArrayBuffer.empty[(Path, Option[java.util.Set[PosixFilePermission]])]
    /** Only the folders that were there when the work was planned. One with something new in it is not empty and stays. */
    def clear(way: Vector[(Path, AnyRef)], disk: Disk): Unit = way.reverse.foreach { (dir, key) =>
      if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) || identity(dir) != key then throw IllegalStateException(s"Another program changed the folder \"${dir.getFileName}\" at this very moment.")
      val rights = Try(Files.getPosixFilePermissions(dir)).toOption
      disk.remove(dir)
      gone.prepend(dir -> rights)
    }
    /** Returns those that could not be made again. */
    def back(disk: Disk): Vector[Path] = gone.toVector.flatMap { (dir, rights) =>
      Option.when(!Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) && Try {
        disk.make(dir)
        rights.foreach(Files.setPosixFilePermissions(dir, _))
      }.isFailure)(dir)
    }

  /** `expected` tells what the person agreed to replace: a file that is another one by now stops everything. Where it
    * knows nothing, what is there when the work begins counts.
    */
  def apply(space: Workspace, wanted: Vector[(String, Option[Array[Byte]])], disk: Disk = Disk,
            expected: String => Option[Option[Array[Byte]]] = _ => None): Either[Trouble, Vector[Step]] =
    plan(space, wanted, expected).left.map(Trouble(_)).flatMap { steps => together(space, steps.map(_._2)) { copy =>
      val done = mutable.ArrayBuffer.empty[Step]
      val stayed = mutable.ArrayBuffer.empty[Path]
      val cleared = mutable.ArrayBuffer.empty[Cleared]
      var harmed = Option.empty[Step]
      def takeBack(step: Step): Unit =
        step.cleared.back(disk)
        cleared += step.cleared
        stayed ++= removed(step, disk)
      steps.iterator.flatMap { (file, step) =>
        val result = Try {
          if step.after.nonEmpty && Files.isDirectory(file, LinkOption.NOFOLLOW_LINKS) then step.cleared.clear(step.way, disk)
          step.folders.foreach { dir =>
            // One that somebody made meanwhile is used, but it is not ours to remove.
            try
              disk.make(dir)
              step.made :+= dir -> identity(dir)
            catch case _: FileAlreadyExistsException if Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) => ()
          }
          put(space, file, step.after, step.before, disk)
        }
        if result.isSuccess then done += step
        else
          takeBack(step)
          // This very file was moved aside and could not come back.
          if result.failed.toOption.exists(_.isInstanceOf[Workspace.Stranded]) then harmed = Some(step)
        result.failed.toOption.map(error => s"Cannot ${if step.after.isEmpty then "delete" else "save"} \"${step.name}\": ${InBackground.message(error)}")
      }.nextOption() match
        case None => Right(done.toVector)
        case Some(reason) =>
          val lost = done.toVector.reverse.filter { step =>
            val back = Try(put(space, space.folder.resolve(step.name), step.before, step.after, disk))
            if back.isSuccess then takeBack(step)
            back.isFailure
          } ++ harmed
          def names(folders: Iterable[Path]) = folders.toVector.map(placed(space, _))
          // A file that came back may have brought its folder, so only what is missing at the end counts.
          Left(Trouble(reason, lost.map(_.name), copy.filter(_ => lost.exists(_.before.nonEmpty)), names(stayed), names(cleared.flatMap(_.back(disk)).distinct)))
    }}

  /** While this runs aivrelon does not copy the folder: half of the files would be a version that never was. What will be
    * replaced or deleted lies in a folder of its own before the first file changes, and goes only when all is well: a full
    * disk or a program that ends in the middle loses nothing.
    */
  private def together(space: Workspace, steps: Vector[Step])(work: Option[Path] => Either[Trouble, Vector[Step]]): Either[Trouble, Vector[Step]] =
    var started = false
    // The files fit together again when the save came to its end or everything is as it was.
    Try(PluginWriting.default.during[Either[Trouble, Vector[Step]]](space.folder, _.fold(_.lost.isEmpty, _ => true)) {
      val old = steps.flatMap(step => step.before.map(step.name -> _))
      val copy = Option.when(old.nonEmpty)(aside(space, old))
      started = true
      val done = work(copy)
      if done.fold(_.kept.isEmpty, _ => true) then copy.foreach(forget(space, _))
      done
    }) match
      case Success(done) => done
      case Failure(error) if started => throw error
      case Failure(error) => Left(Trouble("Nothing could be prepared for saving: " + InBackground.message(error)))

  /** Named after the plugin, so that a person finds it. A long name is cut: the whole one could be too long for the disk. */
  private def recovered(space: Workspace): String = ".recovered-" + space.folder.getFileName.toString.take(40) + "-"
  private def aside(space: Workspace, files: Vector[(String, Array[Byte])]): Path =
    // Beside the plugin is the same disk. Where nobody may write, the folder of temporary files has to do. Its name is for
    // people; whose it is stands in a note, because other plugins may be called almost the same.
    val beside = space.folder.toAbsolutePath.getParent
    val folder = Try(Files.createTempDirectory(beside, recovered(space))).getOrElse(Files.createTempDirectory(recovered(space)))
    try
      val notes = Files.createDirectories(index(space))
      Files.writeString(notes.resolve(java.util.UUID.randomUUID.toString), folder.toString, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE, StandardOpenOption.SYNC)
      files.foreach { (name, bytes) =>
        val file = folder.resolve(name)
        Files.createDirectories(file.getParent)
        Files.write(file, bytes, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE, StandardOpenOption.SYNC)
      }
      folder
    catch case error: Throwable =>
      forget(space, folder)
      throw error
  private def forget(space: Workspace, copy: Path): Unit =
    Try(PluginStore.delete(copy))
    if Files.notExists(copy, LinkOption.NOFOLLOW_LINKS) then noted(space).filter(_._2 == copy).foreach((note, _) => Try(Files.deleteIfExists(note)))
  /** Where Studio keeps in mind the copies of this very folder. */
  private def index(space: Workspace): Path =
    val place = Try(space.folder.toRealPath()).getOrElse(space.folder.toAbsolutePath.normalize)
    PluginStore.defaultRoot.resolveSibling("recovered").resolve(java.util.UUID.nameUUIDFromBytes(place.toString.getBytes("UTF-8")).toString)
  private def noted(space: Workspace): Vector[(Path, Path)] =
    if !Files.isDirectory(index(space)) then Vector.empty
    else Try(Using.resource(Files.list(index(space)))(_.iterator().asScala.toVector)).getOrElse(Vector.empty)
      .flatMap(note => Try(note -> Path.of(Files.readString(note))).toOption)
  /** Earlier contents that a save left there because it could not finish. */
  def unfinished(space: Workspace): Vector[Path] =
    noted(space).map(_._2).filter(Files.isDirectory(_, LinkOption.NOFOLLOW_LINKS)).distinct.sorted
  /** The same in words, with the time of each: a person has to know which save it was before anything is deleted. */
  def earlier(space: Workspace): String =
    val day = java.time.format.DateTimeFormatter.ofPattern("d MMMM yyyy, HH:mm", java.util.Locale.ENGLISH).withZone(java.time.ZoneId.systemDefault)
    def line(path: Path) = s"$path" + Try(s"  (${day.format(Files.getLastModifiedTime(path).toInstant)})").getOrElse("")
    val (copies, stranded) = (unfinished(space), if broken(space) then space.stranded else Vector.empty)
    (if copies.isEmpty then "" else s"\nThe files of ${space.folder} as they were before it are in:\n" + copies.map(line).mkString("\n")) +
      (if stranded.isEmpty then "" else "\nThese files were moved aside and did not get their names back:\n" + stranded.map(line).mkString("\n"))
  /** The last save did not come to its end, so aivrelon takes nothing from this folder until the author has looked at it. */
  def broken(space: Workspace): Boolean = Try(PluginWriting.default.unfinished(space.folder)).getOrElse(false)
  /** The saves that did not end, each by its own name. */
  def failures(space: Workspace): Set[String] = Try(PluginWriting.default.left(space.folder)).getOrElse(Set.empty)
  /** The author takes the files as they are after the saves that were `seen`. False when another one failed since. */
  def accept(space: Workspace, seen: Set[String]): Boolean =
    PluginWriting.default.settle(space.folder, seen)
    !broken(space)

  /** Puts back what was there before these steps. The folders that they made go too when nothing else is in them. Right:
    * folders that should be there or gone and are not.
    */
  def undo(space: Workspace, steps: Vector[Step], disk: Disk = Disk, expected: String => Option[Option[Array[Byte]]] = _ => None): Either[Trouble, Vector[String]] =
    apply(space, steps.reverse.map(step => step.name -> step.before), disk, expected).map { _ =>
      (steps.reverse.flatMap(removed(_, disk)) ++ steps.reverse.flatMap(_.cleared.back(disk))).map(placed(space, _))
    }

  /** Looks for everything that can be known before the first file changes. */
  private def plan(space: Workspace, wanted: Vector[(String, Option[Array[Byte]])], expected: String => Option[Option[Array[Byte]]]): Either[String, Vector[(Path, Step)]] =
    def spelled(name: String) = name.split('/').inits.filter(_.nonEmpty).map(_.mkString("/")).toVector
    // "A" and "a/b" are one place on a disk of Mac or Windows, although neither is there yet.
    val twins = wanted.map(_._1).groupBy(Workspace.plain).values.find(_.size > 1).orElse(
      wanted.filter(_._2.nonEmpty).flatMap((name, _) => spelled(name)).distinct.groupBy(Workspace.plain).values.find(_.size > 1))
    val gone = wanted.collect { case (name, None) => space.folder.resolve(name).normalize }.toSet
    val written = wanted.collect { case (name, Some(_)) => space.folder.resolve(name).normalize -> name }.toMap
    def parents(file: Path) = Iterator.iterate(file.getParent)(_.getParent).takeWhile(dir => dir != null && dir != space.folder).toVector.reverse
    /** What is there besides the files that are deleted now and the folders that held them. */
    def stranger(inside: Vector[Path]): Option[Path] = inside.find(inside =>
      !gone(inside) && !(Files.isDirectory(inside, LinkOption.NOFOLLOW_LINKS) && gone.exists(_.startsWith(inside))))
    // Files go first, so a folder may take the place of a file.
    val ordered = wanted.filter(_._2.isEmpty) ++ wanted.filter(_._2.nonEmpty)
    val made = mutable.HashSet.empty[Path]
    twins.map(names => s"${names.map("\"" + _ + "\"").mkString(" and ")} are the same place on many computers.").toLeft(()).flatMap { _ =>
      ordered.foldLeft[Either[String, Vector[(Path, Step)]]](Right(Vector.empty)) { case (sofar, (name, after)) =>
        for
          steps <- sofar
          file <- space.locate(name)
          folder = Files.isDirectory(file, LinkOption.NOFOLLOW_LINKS)
          // Looked at once: what is judged here is what gives way later.
          inside <- if !folder then Right(Vector.empty) else Try(tree(file).map(path => (path, Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS)))
            .map((path, dir) => path -> Option.when(dir)(identity(path)))).toEither.left.map(error => s"Cannot look into \"$name\": ${InBackground.message(error)}")
          // A file may take the place of a folder when everything in the folder is deleted at the same time.
          _ <- if !folder then Right(()) else if after.isEmpty then Left(s"\"$name\" is a folder.")
            else stranger(inside.map(_._1)).map(other => s"\"$name\" is a folder, and \"${placed(space, other)}\" in it would be lost. Move it away first.").toLeft(())
          _ <- if after.isEmpty then Right(()) else parents(file).collectFirst {
            case dir if written.contains(dir) => s"\"${written(dir)}\" cannot be a file and a folder."
            case dir if Files.exists(dir, LinkOption.NOFOLLOW_LINKS) && !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) && !gone(dir) =>
              s"\"${placed(space, dir)}\" is a file, so \"$name\" cannot be inside it."
          }.toLeft(())
          before <- if folder || !Files.exists(file, LinkOption.NOFOLLOW_LINKS) then Right(None)
            else Try(Option(Files.readAllBytes(file))).toEither.left.map(error => s"Cannot read \"$name\": ${InBackground.message(error)}")
          _ <- if expected(name).forall(same(_, before)) then Right(())
            else Left(s"Another program changed \"$name\" at this very moment, so it was not touched. Look at the file and try again.")
        yield
          val folders = if after.isEmpty then Vector.empty else parents(file).filter(dir => !Files.isDirectory(dir) && made.add(dir))
          val way = inside.collect { case (dir, Some(key)) => dir -> key }
          if after.isEmpty && before.isEmpty then steps else steps :+ (file -> Step(name, before, after, folders, way))
      }
    }

  /** Only what is still as it was before gives way. */
  private def put(space: Workspace, file: Path, bytes: Option[Array[Byte]], before: Option[Array[Byte]], disk: Disk): Unit = bytes match
    case Some(found) => disk.write(space, file, found, before)
    case None => before.foreach(disk.delete(space, file, _))

  private def identity(folder: Path): AnyRef =
    val info = Files.readAttributes(folder, classOf[attribute.BasicFileAttributes], LinkOption.NOFOLLOW_LINKS)
    Option(info.fileKey).getOrElse(info.creationTime)
  /** The empty folders of this step that could not be removed. Those that somebody else made are left alone. */
  private def removed(step: Step, disk: Disk): Vector[Path] =
    step.made.reverse.collect { case (dir, key) if Try(identity(dir)).toOption.contains(key) => dir }.filterNot(remove(_, disk))

  private def tree(folder: Path): Vector[Path] = Using.resource(Files.walk(folder))(_.iterator().asScala.toVector)

  /** Removes a folder that nothing is in. False when an empty one could not be removed. */
  private def remove(folder: Path, disk: Disk): Boolean =
    !Files.isDirectory(folder, LinkOption.NOFOLLOW_LINKS) || Try(disk.remove(folder)).isSuccess ||
      Try(Using.resource(Files.list(folder))(_.findAny().isPresent)).getOrElse(false)

