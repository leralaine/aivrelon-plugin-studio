package studio

import forge.{InBackground, PluginTry, PluginWriting, Threads, TryOutcome, TryRequest}
import java.nio.file.{Files, LinkOption, Path, StandardCopyOption}
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}
import javafx.application.Platform
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try, Using}

/** A plugin that aivrelon shows while it is being written: which version was sent, what aivrelon said about it, and what
  * has to be taken back. This is the only place that knows whether aivrelon may still install something from a folder.
  * Everything is called by the window; what touches the disk runs on one thread of its own, in the order it was asked for.
  * `notes` is a folder of Studio: what was sent is written down there until it was taken back, also by the next start.
  */
final class Updates(requests: PluginTry, notes: Path, say: String => Unit, changed: () => Unit):
  import Updates.*
  private val post = Threads.single("studio-try")
  private var trying = Option.empty[Trial]
  private var closed = false
  /** Those that ended and that aivrelon could not be told about yet. */
  private val leaving = ConcurrentHashMap.newKeySet[Trial]()
  /** Why nobody knows what an earlier Studio left: then any folder may still be waited for. */
  @volatile private var unknown = Option.empty[String]
  post.execute { () =>
    remember()
    takeBack()
    ()
  }

  /** The folder whose new versions go to aivrelon by themselves. */
  def follows: Option[Path] = trying.filter(_.follows).map(_.folder)
  /** aivrelon could not be told yet that nothing of this folder is wanted any more. */
  def unsettled(folder: Path): Boolean = unknown.nonEmpty || leaving.asScala.exists(_.folder == folder)

  /** Folders whose last request has no answer yet: aivrelon may be asking the person about it. */
  private val unanswered = ConcurrentHashMap.newKeySet[Path]()
  def mayAsk(folder: Path): Boolean = unanswered.contains(folder)

  /** `program` is the aivrelon that will be opened by `open`, in this `version`. `follows`: it is known to take updates,
    * to hear a stop and to answer. `done` hears whether the request was written.
    */
  def start(space: Workspace, id: String, program: Path, version: String, follows: Boolean)(open: => Unit)(done: Try[Unit] => Unit): Unit =
    leave()
    val trial = Trial(space.folder, notes.resolve(java.util.UUID.randomUUID.toString), Some(Route(PluginTry.Target(program, version), follows)))
    trying = Some(trial)
    trial.sending = true
    changed()
    post.execute { () =>
      val outcome = Try(if !trial.over then
        // Taken before the request: what is saved after it is sent once more.
        val now = space.look(true)
        trial.send(requests, id)
        unanswered.add(trial.folder)
        trial.sent = now
        open)
      Platform.runLater { () =>
        trial.sending = false
        if trying.contains(trial) then
          if outcome.isFailure then leave()
          done(outcome)
      }
    }

  /** What aivrelon said about the last request, read away from the window. The number is taken now: by the time the answer
    * arrives the same trial may have sent another version.
    */
  def question: () => Option[Heard] =
    val asked = for trial <- trying if !trial.sending; request <- trial.last yield (trial, request)
    () => asked.map((trial, request) => Heard(trial, request, requests.outcome(request), trial.route.exists(route => requests.speaks(route.to.program))))

  /** Back on the thread of the window, with the files as they are now. */
  def heard(answer: Option[Heard], now: Workspace.Look): Unit = if !closed then
    if !leaving.isEmpty || unknown.nonEmpty then post.execute(() => { takeBack(); () })
    for found <- answer; trial <- trying if (found.trial eq trial) && !trial.sending do
      val newer = trial.sent.differs(now)
      if trial.last.contains(found.request) then found.outcome.foreach(hear(trial, _, newer))
      if trying.contains(trial) && newer then
        if trial.follows then update(trial)
        else if !trial.warned then
          trial.warned = true
          say(if found.speaks then "This aivrelon can take updates now. Press Try, and what you save goes there by itself."
          else "What you save does not go to this aivrelon by itself. Press Try to send it.")

  /** One version is sent once: also one that was saved while aivrelon was being opened. */
  private def update(trial: Trial): Unit =
    trial.sending = true
    post.execute { () =>
      // Stop may have come first: then nothing is written any more.
      val outcome = Try(if trial.over then None else
        val space = Workspace(trial.folder)
        val now = space.look(true)
        Some((now, space.manifest match
          case Right(manifest) => Right { trial.send(requests, manifest.id); unanswered.add(trial.folder) }
          // The files are not a plugin now, so an older request about them is worth nothing.
          case Left(problems) => Left { trial.withdraw(requests); problems })))
      Platform.runLater { () =>
        trial.sending = false
        if trying.contains(trial) then outcome match
          case Success(Some((now, sent))) =>
            trial.sent = now
            if sent.isRight then
              say("Sent the new version to aivrelon")
              silence(())
            else say("aivrelon keeps the last version: plugin.json has mistakes now")
          case Success(None) => ()
          case Failure(_: Replaced) => stop("Another aivrelon was installed meanwhile, so the updates ended. Press Try to send the plugin to it.")
          // Not sent, so the next look tries again.
          case Failure(error) => say("The new version did not reach aivrelon: " + InBackground.message(error))
      }
    }

  private def hear(trial: Trial, outcome: TryOutcome, newer: Boolean): Unit =
    trial.answered = true
    unanswered.remove(trial.folder)
    // Above some size only the names, sizes and times of the files are compared.
    val blind = trial.sent.unknown.fold("")(why => s", except a change that keeps the size and the time of a file: $why")
    outcome match
      case TryOutcome.Installed if !trial.follows => say("aivrelon installed the version that you sent. Press Try again for a newer one.")
      // aivrelon copies the folder when it comes to the request, so what it has may be newer than what was sent.
      case TryOutcome.Installed if newer => say("aivrelon installed this plugin. The files changed since they were sent, so they go there once more.")
      case TryOutcome.Installed => say(s"aivrelon installed what you saved. What you save next goes there too$blind.")
      case TryOutcome.Superseded => say("aivrelon did not need this version: a newer one was there first")
      // An earlier version may be installed there, and it stays as it was.
      case TryOutcome.Declined => stop("aivrelon did not install this version: its question was answered with no. What was there before stays. Press Try to ask again.")
      case TryOutcome.Failed(reason) => say("aivrelon could not take this version: " + reason.linesIterator.nextOption().getOrElse(""))

  /** Says so when aivrelon does not answer this version. `left` runs when it did not even take it. */
  def silence(left: => Unit): Unit = trying.foreach { trial =>
    val request = trial.last
    trial.answered = false
    val patience = javafx.animation.PauseTransition(javafx.util.Duration.seconds(20))
    // A question may not open while an animation is being finished.
    patience.setOnFinished(_ => Platform.runLater: () =>
      if !closed && trying.contains(trial) && trial.last == request && !trial.answered then
        if request.exists(requests.waiting) then
          say("aivrelon has not taken this version yet. Is it running?")
          left
        else say("aivrelon took the plugin and has not answered yet. It may be asking you, or it is an older version that does not answer."))
    patience.play()
  }

  /** What aivrelon has not installed yet is taken back too. */
  def leave(): Unit = trying.foreach { trial =>
    trial.over = true
    trying = None
    leaving.add(trial)
    changed()
    post.execute(() => takeBack().foreach(error => Platform.runLater(() => if !closed then
      say(s"aivrelon could not be told to stop updating ${trial.folder.getFileName}, so it may still install its last version: " + InBackground.message(error)))))
  }
  def stop(reason: String): Unit =
    leave()
    say(reason)

  /** On the thread of `post` only. Returns what went wrong. */
  private def takeBack(): Option[Throwable] =
    if unknown.nonEmpty then remember()
    unknown.map(IllegalStateException(_)).orElse(takenBack())
  private def takenBack(): Option[Throwable] = leaving.asScala.toVector.flatMap(trial =>
    Try {
      trial.withdraw(requests)
      Files.deleteIfExists(trial.note)
    } match
      case Success(_) =>
        leaving.remove(trial)
        None
      case Failure(error) => Some(error)).headOption

  /** What a Studio that has ended sent and did not take back any more. One note that cannot be read may be about any
    * folder, so it is not passed over.
    */
  private def remember(): Unit = Try {
    if !Files.exists(notes, LinkOption.NOFOLLOW_LINKS) then Vector.empty
    else Using.resource(Files.list(notes))(_.iterator().asScala.toVector).filterNot(_.getFileName.toString.startsWith(".")).flatMap { note =>
      Files.readString(note).split("\n", -1) match
        case Array(owner, _*) if PluginWriting.living(owner) => None
        case Array(_, id, turn, route, updates, folder, path) =>
          val trial = Trial(Path.of(folder), note, None)
          trial.over = true
          trial.last = Some(TryRequest(id, Path.of(path), turn.toLong, updates.toBoolean, route))
          Some(trial)
        // aivrelon has forgotten a request of that age.
        case _ if Files.getLastModifiedTime(note).toMillis < System.currentTimeMillis - 24 * 60 * 60 * 1000 =>
          Files.deleteIfExists(note)
          None
        case _ => throw IllegalStateException(s"A note about an earlier Try cannot be read. Answer the questions about plugins in aivrelon, then delete it:\n$note")
    }
  } match
    case Success(found) =>
      val known = leaving.asScala.map(_.note).toSet
      found.filterNot(trial => known(trial.note)).foreach(leaving.add)
      unknown = None
    case Failure(error) => unknown = Some(InBackground.message(error))

  /** Waits until aivrelon cannot install anything of this folder any more, also when an earlier attempt to stop it
    * failed. Not for the thread of the window. Left: why that is not sure.
    */
  def settled(folder: Path): Either[String, Unit] =
    Try(post.submit[Option[Throwable]](() => takeBack()).get(5, TimeUnit.SECONDS)).toEither.left.map(InBackground.message)
      .flatMap(error => if unsettled(folder) then Left(error.fold("It is still being told.")(InBackground.message)) else Right(()))

  /** Nobody will hear aivrelon any more. The window closes at once, and Studio ends when everything is taken back. What
    * could not be is written in `notes`, and the next start goes on with it.
    */
  def close(): Unit = if !closed then
    leave()
    closed = true
    post.shutdown()
    Threads.lasting("studio-try-end", () => { post.awaitTermination(10, TimeUnit.SECONDS); () }): Unit

object Updates:
  /** What one look found out. */
  final class Heard(private[Updates] val trial: Trial, private[Updates] val request: TryRequest, private[Updates] val outcome: Option[TryOutcome], private[Updates] val speaks: Boolean)
  /** Where a trial goes, as the person agreed to it. It never changes while the trial lasts. */
  private[Updates] final case class Route(to: PluginTry.Target, follows: Boolean)
  private final class Replaced extends Exception("Another aivrelon stands in its place now. Try again.")

  /** Only the thread that writes the requests calls `send` and `withdraw`. */
  private[Updates] final class Trial(val folder: Path, val note: Path, val route: Option[Route]):
    /** The person does not want it any more. */
    @volatile var over = false
    @volatile var last = Option.empty[TryRequest]
    /** One name for all versions of this trial, until something of it was taken back: that ends the name for good. */
    private var name = PluginTry.route()
    /** The last version that aivrelon was given. */
    @volatile var sent = Workspace.Look(Vector.empty, None)
    var sending = false
    var answered = false
    /** The person knows that this aivrelon gets only what Try sends. */
    var warned = false
    def follows: Boolean = route.exists(_.follows)
    def send(requests: PluginTry, next: String): Unit = route.foreach { way =>
      // The person agreed to this very program. An older one in its place would switch a plugin on without asking.
      if requests.version(way.to.program) != way.to.version || way.follows && !requests.speaks(way.to.program) then throw Replaced()
      // The plugin got another id: aivrelon must not install it under the old one.
      if last.exists(_.id != next) then withdraw(requests)
      requests.request(next, folder, Option.when(way.follows)(way.to), name, made =>
        // Written down before aivrelon can see it: whatever happens to Studio, somebody can take it back.
        write(made)
        last = Some(made))
    }
    def withdraw(requests: PluginTry): Unit = last.foreach { request =>
      requests.withdraw(request)
      last = None
      name = PluginTry.route()
    }
    /** The earlier note counts until this one is complete. */
    private def write(made: TryRequest): Unit =
      Files.createDirectories(note.getParent)
      val temp = Files.createTempFile(note.getParent, ".", ".tmp")
      try
        Files.writeString(temp, Vector(PluginWriting.here, made.id, made.turn, made.route, made.updates, folder, made.folder).mkString("\n"))
        Files.move(temp, note, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      finally { Files.deleteIfExists(temp); () }
