package forge

import java.nio.file.{Files, LinkOption, Path, StandardCopyOption}
import java.nio.file.attribute.FileTime
import java.time.Instant
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** A folder that Plugin Studio wants to see at work. `turn` grows with every request, so an answer is never taken for
  * the answer to another one.
  */
case class TryRequest(
  id: String,
  folder: Path,
  turn: Long,
  /** Later versions come from this very folder. Otherwise it is a copy made for this one request. */
  updates: Boolean = false,
  /** One name for everything that belongs to one press of Try, and for nothing else on this computer. What Plugin
    * Studio takes back is this, so two of them never take back or answer each other's requests.
    */
  route: String = ""
)

/** What became of it. */
enum TryOutcome:
  case Installed, Declined

  /** This one was not needed: a newer version of the same folder went first. */
  case Superseded

  /** Plugin Studio took it back in time. */
  case Withdrawn

  /** aivrelon found it only when it was too old, so nobody was asked. */
  case Expired
  case Failed(reason: String)

/** How Plugin Studio hands a plugin to aivrelon: a small file with the path of the plugin folder. aivrelon takes the
  * file away, checks the plugin like any other and asks the user before it first runs. Then it writes down what became
  * of the request, so Plugin Studio does not have to guess.
  *
  * There are two places for requests. In `try2` the number of the request and the version of aivrelon that it is for
  * stand in the file, and its name tells which aivrelon that is. Only one that answers, hears a stop and asks about a
  * plugin that is switched off looks there, and it says so (`speaks`). `try` is for older ones: the file holds the path
  * alone and its time is the number. They read the folder whenever they come to it and hear no stop, so they get a copy
  * of it (`tries`) that nobody changes. Whoever takes a file renames it first, so a newer one with the same name is
  * never deleted unread.
  */
final class PluginTry(home: Path):
  private val older = home.resolve("try")
  private val requests = home.resolve("try2")
  private val places = Vector(requests, older)
  private val speakers = home.resolve("speaks")
  private val outcomes = home.resolve("tried")
  private val location = home.resolve("app")
  private val copies = home.resolve("tries")

  /** Asks. `to` is an aivrelon that is known to answer, in the version that the author agreed to; without it the
    * request is for whoever finds it. `announce` hears of the request before anybody can see it: it can be taken back
    * from then on.
    */
  def request(
    id: String,
    folder: Path,
    to: Option[PluginTry.Target] = None,
    route: String = PluginTry.route(),
    announce: TryRequest => Unit = _ => ()
  ): TryRequest =
    val path = folder.toAbsolutePath.normalize
    to match
      case Some(target) =>
        Files.createDirectories(requests)
        val made = TryRequest(id, path, PluginTry.next(), updates = true, route)
        announce(made)
        write(requests.resolve(s"$id@${speaker(target.program)}@$route"), s"${made.turn}\n${target.version}\n$path")
        made
      case None =>
        Files.createDirectories(older)
        Files.createDirectories(copies)
        forgetCopies(Instant.now())
        val first = PluginTry.next()
        val copy = copies.resolve(s"$id@$route")
        val temp = Files.createTempFile(older, ".", ".tmp")
        try
          Files.writeString(temp, copy.toString)
          // Some disks keep the time in steps of up to two seconds. The number is settled before anybody sees the file.
          val turn = Iterator(first, first + 2000).map { millis =>
            Files.setLastModifiedTime(temp, FileTime.fromMillis(millis))
            Files.getLastModifiedTime(temp).toMillis
          }.find(_ >= first).getOrElse(throw java.io.IOException("This disk does not keep the time of a file."))
          PluginTry.used(turn)
          val made = TryRequest(id, copy, turn, updates = false, route)
          // The folder is new, so what a failure deletes below is always the own copy.
          Files.createDirectory(copy)
          try
            PluginStore.settled(path, copy, PluginWriting(home))(())
            announce(made)
            Files.move(temp, older.resolve(id), StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
            made
          catch
            case scala.util.control.NonFatal(error) =>
              Problems.ignore("It is deleted after a day")(PluginStore.delete(copy))
              throw error
        finally Problems.ignore("An unfinished request has a name that nobody reads")(Files.deleteIfExists(temp))

  /** The files in which this request may lie. The one for older programs is shared: another request may take its place
    * at any moment.
    */
  private def files(request: TryRequest): Vector[Path] =
    own(request) ++ Option.when(holds(older.resolve(request.id), request))(older.resolve(request.id))
  private def own(request: TryRequest): Vector[Path] =
    val end = s"@${request.route}"
    names(requests).filter { file =>
      val name = file.getFileName.toString
      name.startsWith(request.id + "@") && name.endsWith(end)
    }
  private def holds(file: Path, request: TryRequest): Boolean =
    Try(Files.readString(file).trim).toOption.contains(request.folder.toString)
  private def names(place: Path): Vector[Path] =
    if !Files.isDirectory(place, LinkOption.NOFOLLOW_LINKS) then Vector.empty
    else Using.resource(Files.list(place))(_.iterator().asScala.toVector)

  /** aivrelon has not taken this request yet. */
  def waiting(request: TryRequest): Boolean =
    files(request).exists(file => Try(number(file)).toOption.contains(request.turn))

  /** Takes back everything of this route, also when aivrelon took it and has not installed it yet. It fails when that
    * cannot be made sure of.
    */
  def withdraw(request: TryRequest): Unit =
    Files.createDirectories(outcomes)
    // Its being there is all that counts, so nobody can write an older stop over a newer one.
    write(stop(request.route), "stop")
    // An older aivrelon hears no stop. One that is about to read the copy finds nothing, instead of a half.
    val copy = copies.resolve(s"${request.id}@${request.route}")
    if Files.exists(copy, LinkOption.NOFOLLOW_LINKS) then
      val gone = copies.resolve("." + java.util.UUID.randomUUID)
      Files.move(copy, gone, StandardCopyOption.ATOMIC_MOVE)
      Problems.ignore("It is deleted after a day")(PluginStore.delete(gone))
    // Nobody can do anything with what is left of them now.
    own(request).foreach(file => Problems.ignore("aivrelon drops it")(Files.deleteIfExists(file)))
    // Taken first and then read, so what is deleted is never the request of somebody else.
    val shared = older.resolve(request.id)
    if holds(shared, request) then
      claim(shared).foreach { taken =>
        Problems.ignore("aivrelon drops it") {
          // Without replacing: a still newer one may be there already.
          if !holds(taken, request) && Files.notExists(shared) then Files.move(taken, shared)
          else Files.deleteIfExists(taken)
        }
      }

  /** An aivrelon that takes a request takes it soon. */
  private def forgetCopies(now: Instant): Unit =
    val day = FileTime.from(now.minusSeconds(24 * 60 * 60))
    Problems.ignore("Old copies are deleted with the next request") {
      Using.resource(Files.list(copies))(_.iterator().asScala.toVector).filter(copy =>
        Files.getLastModifiedTime(copy).compareTo(day) < 0
      ).foreach(PluginStore.delete)
    }

  /** Plugin Studio does not want this request any more. When nobody can tell, it does not either. One that waited for
    * half a day behind a question is over too: its stop is kept for a whole day, so it is never missed.
    */
  def withdrawn(request: TryRequest, now: Instant = Instant.now()): Boolean =
    request.turn < now.minusSeconds(12 * 60 * 60).toEpochMilli ||
      stopped(request.route)

  /** Nothing of this route is wanted any more. Another Plugin Studio may have said so. */
  def stopped(route: String): Boolean = route.nonEmpty && !Files.notExists(stop(route))
  private def stop(route: String): Path = outcomes.resolve(PluginTry.stopMark + "@" + route)

  /** aivrelon says what became of a request. */
  def answer(request: TryRequest, outcome: TryOutcome): Unit =
    Files.createDirectories(outcomes)
    val words = outcome match
      case TryOutcome.Installed      => "installed"
      case TryOutcome.Declined       => "declined"
      case TryOutcome.Superseded     => "superseded"
      case TryOutcome.Withdrawn      => "withdrawn"
      case TryOutcome.Expired        => "expired"
      case TryOutcome.Failed(reason) => "failed\n" + reason.take(2000)
    forget(Instant.now())
    write(answered(request), words)

  /** The answer to this request, once; None while there is none. An older aivrelon never answers. Every request has its
    * own file, so nobody can take the answer to another one.
    */
  def outcome(request: TryRequest): Option[TryOutcome] =
    claim(answered(request)).flatMap { taken =>
      val text = Try(Files.readString(taken)).getOrElse("")
      Files.deleteIfExists(taken)
      text.split("\n", 2).toVector match
        case "installed" +: _  => Some(TryOutcome.Installed)
        case "declined" +: _   => Some(TryOutcome.Declined)
        case "superseded" +: _ => Some(TryOutcome.Superseded)
        case "withdrawn" +: _  => Some(TryOutcome.Withdrawn)
        case "expired" +: _    => Some(TryOutcome.Expired)
        case "failed" +: rest  => Some(TryOutcome.Failed(rest.mkString.trim))
        // A later aivrelon may answer with words that this Plugin Studio does not know.
        case word +: _ if word.trim.nonEmpty =>
          Some(TryOutcome.Failed(s"It answered \"${word.trim.take(40)}\". Update Plugin Studio to read this answer."))
        case _ => None
    }
  private def answered(request: TryRequest): Path =
    outcomes.resolve(s"${request.id}@${request.route}@${request.turn}")

  /** Answers that nobody has fetched for a day, and stops of requests that nobody has any more. */
  private def forget(now: Instant): Unit =
    val day = FileTime.from(now.minusSeconds(24 * 60 * 60))
    Problems.ignore("Old answers are deleted with the next one") {
      Using.resource(Files.list(outcomes))(_.iterator().asScala.toVector).filter(file =>
        file.getFileName.toString.contains("@") && Files.getLastModifiedTime(file).compareTo(day) < 0
      ).foreach(Files.deleteIfExists(_))
    }

  /** Folders to try, each once. `program` is the aivrelon that asks, in the version that runs: what is meant for
    * another one stays for that one, also when it was put in the place of this one meanwhile. Requests older than ten
    * minutes are not taken, and Plugin Studio is told so.
    */
  def take(now: Instant = Instant.now(), program: Option[PluginTry.Target] = None): Vector[TryRequest] =
    val mine = program.flatMap(target => Try("@" + speaker(target.program) + "@").toOption)
    places.filter(Files.isDirectory(_, LinkOption.NOFOLLOW_LINKS)).flatMap { place =>
      Using.resource(Files.list(place))(_.iterator().asScala.toVector)
        .filter { file =>
          val name = file.getFileName.toString
          !name.startsWith(".") && Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) &&
          (place == older || mine.exists(name.contains(_)) &&
            Try(Files.readString(file).linesIterator.drop(1).next()).toOption == program.map(_.version))
        }.sorted
        .flatMap(file => claim(file).map(file.getFileName.toString.split('@').toVector -> _))
        .flatMap { (name, taken) =>
          val found = Try {
            if Files.size(taken) > 4096 then None
            else
              val turn = number(taken)
              val text = Files.readString(taken)
              // What a later Plugin Studio writes after the path is not read.
              val path = Path.of((if place == requests then text.split("\n", 4)(2) else text).trim)
              // The copy for an older program is called after the route too.
              val route =
                if place == requests then name.last
                else if path.getParent == copies then path.getFileName.toString.split("@", 2).drop(1).mkString
                else ""
              // A released Plugin Studio writes its own folder into `try`. Only what lies in `tries` is a copy.
              Some(TryRequest(name.head, path, turn, updates = place == requests || path.getParent != copies, route))
          }.toOption.flatten
          Files.deleteIfExists(taken)
          found.filter { request =>
            // Whoever waits hears why nothing comes of it. Only a request with a place for answers has somebody waiting.
            def drop(why: TryOutcome): Boolean =
              if place == requests then Problems.ignore("Plugin Studio is not told")(answer(request, why))
              false
            if stopped(request.route) then false
            else if request.turn <= now.minusSeconds(600).toEpochMilli then drop(TryOutcome.Expired)
            else if !request.folder.isAbsolute || !Files.isDirectory(request.folder) then
              drop(TryOutcome.Failed("The folder of the plugin is gone."))
            else !withdrawn(request, now)
          }
        }
    }.sortBy(_.turn)

  /** Only one program gets the file, and nobody writes to it any more. */
  private def claim(file: Path): Option[Path] =
    val taken = file.resolveSibling(".taken-" + java.util.UUID.randomUUID)
    Try(Files.move(file, taken, StandardCopyOption.ATOMIC_MOVE)).toOption
  private def number(file: Path): Long =
    if file.getParent == requests then Files.readString(file).takeWhile(_ != '\n').toLong
    else Files.getLastModifiedTime(file).toMillis

  /** aivrelon notes where it is installed, so that Plugin Studio can open it. */
  def installedAt(program: Path, version: String): Unit =
    if !app.contains(program) then
      Files.createDirectories(home)
      write(location, program.toString)
    if !speaks(program) then
      Files.createDirectories(speakers)
      write(speakers.resolve(speaker(program)), version)

  /** This very program has told that it answers and looks into the place for that. Another version that was put in its
    * place has not.
    */
  def speaks(program: Path): Boolean =
    Try(Files.readString(speakers.resolve(speaker(program))) == version(program)).getOrElse(false)
  private def speaker(program: Path): String =
    java.util.UUID.nameUUIDFromBytes(program.toRealPath().toString.getBytes("UTF-8")).toString

  /** Another one stands under this path when this is not the same any more: its launcher or anything of the program
    * itself, which an update may replace without the launcher.
    */
  def version(program: Path): String =
    def mark(file: Path): String =
      val info = Files.readAttributes(file, classOf[java.nio.file.attribute.BasicFileAttributes])
      s"${file.getFileName} ${info.lastModifiedTime} ${info.size} ${info.fileKey}"
    val real = program.toRealPath()
    // Where jpackage puts the program on a Mac, on Linux and on Windows.
    val parts = Vector("../app", "../lib/app", "app").map(real.getParent.resolve(_).normalize).filter(
      Files.isDirectory(_)
    ).flatMap(place => Using.resource(Files.list(place))(_.iterator().asScala.toVector)).filter(file =>
      Files.isRegularFile(file) && Vector(".jar", ".cfg").exists(file.getFileName.toString.endsWith)
    )
    java.util.UUID.nameUUIDFromBytes((real +: parts.sorted).map(mark).mkString("\n").getBytes("UTF-8")).toString
  def app: Option[Path] =
    Try(Path.of(Files.readString(location).trim)).toOption.filter(path => path.isAbsolute && Files.isRegularFile(path))

  private def write(file: Path, text: String): Unit =
    val temp = Files.createTempFile(file.getParent, ".", ".tmp")
    try
      Files.writeString(temp, text)
      Files.move(temp, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    finally
      Files.deleteIfExists(temp)
      ()

object PluginTry:
  /** An aivrelon, and which version of it. */
  case class Target(program: Path, version: String)
  def route(): String = java.util.UUID.randomUUID.toString
  private val stopMark = ".stopped"
  private var last = 0L

  /** Greater than every number before it, whatever the clock does. */
  private def next(): Long = synchronized {
    last = System.currentTimeMillis().max(last + 1)
    last
  }
  private def used(turn: Long): Unit = synchronized { last = last.max(turn) }
  def default: PluginTry = PluginTry(PluginStore.defaultRoot.getParent)
