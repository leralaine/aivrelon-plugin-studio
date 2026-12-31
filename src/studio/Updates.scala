package studio

import forge.{InBackground, PluginTry, PluginWriting, Threads, TryOutcome, TryRequest}
import java.nio.channels.FileChannel
import java.nio.file.{Files, LinkOption, Path, StandardCopyOption, StandardOpenOption}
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
  @volatile private var trying = Option.empty[Trial]
  private var closed = false
  /** Those that ended and that aivrelon could not be told about yet. */
  private val leaving = ConcurrentHashMap.newKeySet[Trial]()
  /** Notes of an earlier Studio that nobody can read: then their folder, or any one, may still be waited for. */
  @volatile private var doubts = Vector.empty[Doubt]
  /** Requests without an answer yet: aivrelon may be asking the person about them, also after they were taken back and
    * after Studio was started again. The value is the folder, and whether a note about it lies on the disk.
    */
  private val unanswered = ConcurrentHashMap[TryRequest, (Path, Boolean)]()
  post.execute { () =>
    remember(None)
    takeBack()
    ()
  }

  /** The folder whose new versions go to aivrelon by themselves. */
  def follows: Option[Path] = trying.filter(_.follows).map(_.folder)
  /** Another Studio that runs now sends new versions of this folder. */
  def elsewhere(folder: Path): Boolean = Try(listed.filterNot(question).exists(note => parse(note).exists(found =>
    found.updates && PluginWriting.living(found.owner) && one(found.folder, folder) && !trying.exists(_.note == note)))).getOrElse(false)
  /** aivrelon could not be told yet that nothing of this folder is wanted any more. */
  def unsettled(folder: Path): Boolean = doubts.exists(_.folder.forall(one(_, folder))) || leaving.asScala.exists(trial => one(trial.folder, folder))
  /** Whichever Studio sent it: one that runs now says so in its reminder. */
  def mayAsk(folder: Path): Boolean = unanswered.values.asScala.exists((place, _) => one(place, folder)) ||
    Try(listed.filter(question).exists(note => parse(note).exists(found => !stale(found.request) && one(found.folder, folder)))).getOrElse(false)
  private def question(note: Path): Boolean = note.getFileName.toString.startsWith(asking)

  /** Answers that were read. One thread reads them while another may just be writing the question down. */
  private val had = ConcurrentHashMap.newKeySet[TryRequest]()
  private def read(request: TryRequest): Option[TryOutcome] =
    val outcome = requests.outcome(request)
    if outcome.nonEmpty then synchronized { had.add(request); forgotten(request) }
    outcome
  private def reminder(request: TryRequest): Path = notes.resolve(s"$asking${request.route}@${request.turn}")
  /** The next Studio has to know about this question too. */
  private def keep(request: TryRequest, folder: Path): Unit = synchronized {
    if !had.contains(request) then
      write(reminder(request), PluginWriting.here, request, folder)
      unanswered.put(request, (folder, true)): Unit
  }
  private def forgotten(request: TryRequest): Unit =
    unanswered.remove(request)
    Try(Files.deleteIfExists(reminder(request))): Unit
  /** Looks for answers to all requests but the last one of the trial that goes on. */
  private def answers(): Unit =
    // A Studio that has ended since waits for its answers no more, so this one does.
    Try(listed).getOrElse(Vector.empty).filter(question).flatMap(parse).filter(known => !stale(known.request) && !PluginWriting.living(known.owner))
      .foreach(known => unanswered.putIfAbsent(known.request, (known.folder, true)))
    unanswered.asScala.toVector.foreach { case (request, (_, noted)) =>
    if !trying.exists(_.last.contains(request)) && (stale(request) || read(request).nonEmpty || noted && Files.notExists(reminder(request))) then forgotten(request)
  }
  /** aivrelon has forgotten a request of that age. */
  private def stale(request: TryRequest): Boolean = request.turn < System.currentTimeMillis - day

  /** One Studio at a time sends or takes back. */
  private def alone[A](work: => A): A = Updates.synchronized {
    Files.createDirectories(notes)
    Using.resource(FileChannel.open(notes.resolve(".lock"), StandardOpenOption.CREATE, StandardOpenOption.WRITE)) { channel =>
      channel.lock()
      work
    }
  }
  /** Another Studio took this trial back: it saves in the same folder and wants nothing to start. */
  private def ended(trial: Trial): Boolean = trial.noted && !trial.over && (requests.stopped(trial.name) || Files.notExists(trial.note))
  private def deliver(trial: Trial, id: String): Unit = alone {
    if ended(trial) then throw Ended()
    // aivrelon may be asking about an earlier version while the next one is on its way.
    trial.last.filter(unanswered.containsKey).foreach(old => if requests.waiting(old) then forgotten(old) else keep(old, trial.folder))
    trial.send(requests, id)
    // Written down at once, so another Studio with this folder knows about the question too.
    trial.last.foreach(made => Try(keep(made, trial.folder)).failed.foreach(_ => unanswered.put(made, (trial.folder, false))))
  }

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
        deliver(trial, id)
        trial.sent = now
        try open catch case scala.util.control.NonFatal(error) => throw NotOpened(error))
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
    // Without a request too: plugin.json had mistakes, and the next version goes when it is right again.
    val asked = for trial <- trying if !trial.sending yield (trial, trial.last)
    () =>
      answers()
      asked.map((trial, request) => Heard(trial, request, request.flatMap(read), trial.route.exists(route => requests.speaks(route.to.program)), ended(trial)))

  /** Back on the thread of the window, with the files as they are now. */
  def heard(answer: Option[Heard], now: Workspace.Look): Unit = if !closed then
    if !leaving.isEmpty || doubts.nonEmpty then post.execute(() => { takeBack(); () })
    for found <- answer; trial <- trying if (found.trial eq trial) && !trial.sending do
      val newer = trial.sent.differs(now)
      if trial.last == found.request then found.outcome.foreach(hear(trial, _, newer))
      if trying.contains(trial) && found.ended && trial.last == found.request then stop(taken)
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
          case Right(manifest) => Right(deliver(trial, manifest.id))
          // The files are not a plugin now, so an older request about them is worth nothing.
          case Left(problems) => Left { alone(end(trial)); problems })))
      Platform.runLater { () =>
        trial.sending = false
        if trying.contains(trial) then outcome match
          case Success(Some((now, sent))) =>
            trial.sent = now
            if sent.isRight then
              say("Sent the new version to aivrelon")
              silence(())
            else say("Nothing new goes to aivrelon until plugin.json is right again: it has mistakes now")
          case Success(None) => ()
          case Failure(_: Ended) => stop(taken)
          case Failure(_: Replaced) => stop("Another aivrelon was installed meanwhile, so the updates ended. Press Try to send the plugin to it.")
          // Not sent, so the next look tries again.
          case Failure(error) => say("The new version did not reach aivrelon: " + InBackground.message(error))
      }
    }

  private def hear(trial: Trial, outcome: TryOutcome, newer: Boolean): Unit =
    trial.answered = true
    trial.last.foreach(forgotten)
    // Above some size only the names, sizes and times of the files are compared.
    val blind = trial.sent.unknown.fold("")(why => s", except a change that keeps the size and the time of a file: $why")
    outcome match
      case TryOutcome.Installed if !trial.follows => say("aivrelon installed the version that you sent. Press Try again for a newer one.")
      // aivrelon copies the folder when it comes to the request, so what it has may be newer than what was sent.
      case TryOutcome.Installed if newer => say("aivrelon installed this plugin. The files changed since they were sent, so they go there once more.")
      case TryOutcome.Installed => say(s"aivrelon installed this plugin from your folder. What you save next goes there too$blind.")
      case TryOutcome.Superseded => say("aivrelon did not need this version: a newer one was there first")
      case TryOutcome.Withdrawn => say("aivrelon did not install this version, because the request had been taken back. Press Try to send it again.")
      case TryOutcome.Expired => say("aivrelon found this version only after more than ten minutes, so it asked nobody and installed nothing. Press Try to send it again.")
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
        else say("aivrelon has not answered yet. It may be asking you, or it is an older version that does not answer. If it shows no question, press Try again."))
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

  /** On the thread of `post` only. `about` is a folder that no Studio may send any more. Returns what went wrong. */
  private def takeBack(about: Option[Path] = None): Option[Throwable] =
    if doubts.nonEmpty || about.nonEmpty then remember(about)
    doubts.headOption.map(doubt => IllegalStateException(doubt.reason)).orElse(takenBack())
  private def takenBack(): Option[Throwable] = leaving.asScala.toVector.flatMap(trial =>
    Try(alone {
      end(trial)
      Files.deleteIfExists(trial.note)
    }) match
      case Success(_) =>
        leaving.remove(trial)
        None
      case Failure(error) => Some(error)).headOption
  /** Takes the last request back. What aivrelon had already may be open there as a question. */
  private def end(trial: Trial): Unit = trial.last.foreach { request =>
    if unanswered.containsKey(request) then
      if requests.waiting(request) || read(request).nonEmpty then forgotten(request) else keep(request, trial.folder)
    trial.withdraw(requests)
  }

  private def listed: Vector[Path] =
    if !Files.exists(notes, LinkOption.NOFOLLOW_LINKS) then Vector.empty
    else Using.resource(Files.list(notes))(_.iterator().asScala.toVector).filterNot(_.getFileName.toString.startsWith("."))
  /** What a Studio that has ended sent and did not take back any more, and what one that runs sends from the folder
    * `about`. A note that cannot be read may be about any folder, so it is named and counts until aivrelon has forgotten
    * its request; it does not hide the others.
    */
  private def remember(about: Option[Path]): Unit = doubts = Try(listed) match
    case Failure(error) => Vector(Doubt(None, s"The notes about earlier tries cannot be read: $notes. ${InBackground.message(error)}"))
    case Success(found) => found.flatMap { note =>
      parse(note) match
        case Some(known) if question(note) =>
          // The Studio that sent it and runs now waits for the answer itself.
          if stale(known.request) then Try(Files.deleteIfExists(note)) else if !PluginWriting.living(known.owner) then unanswered.putIfAbsent(known.request, (known.folder, true))
          None
        case Some(known) =>
          val runs = PluginWriting.living(known.owner)
          if !trying.exists(_.note == note) && !leaving.asScala.exists(_.note == note) && (!runs || known.updates && about.exists(one(_, known.folder))) then
            val trial = Trial(known.folder, note, None)
            trial.over = true
            trial.last = Some(known.request)
            unanswered.putIfAbsent(known.request, (known.folder, false))
            leaving.add(trial)
          None
        case None if Files.notExists(note) => None
        case None =>
          val old = Try(Files.getLastModifiedTime(note).toMillis < System.currentTimeMillis - day).getOrElse(false)
          if old then Try(Files.deleteIfExists(note))
          Option.when(!old && !question(note))(Doubt(place(note),
            s"A note about an earlier Try cannot be read. Answer the questions about plugins in aivrelon, then delete it, or wait a day:\n$note"))
    }

  /** Waits until aivrelon cannot install anything of this folder any more, whichever Studio sent it and also when an
    * earlier attempt to stop it failed. Not for the thread of the window. Left: why that is not sure.
    */
  def settled(folder: Path): Either[String, Unit] =
    Try(post.submit[Option[Throwable]](() => takeBack(Some(folder))).get(5, TimeUnit.SECONDS)).toEither.left.map(InBackground.message)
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
  final class Heard(private[Updates] val trial: Trial, private[Updates] val request: Option[TryRequest], private[Updates] val outcome: Option[TryOutcome], private[Updates] val speaks: Boolean,
                    /** Another Studio took it back. */ private[Updates] val ended: Boolean)
  /** The request was handed over, but aivrelon could not be opened. */
  final class NotOpened(cause: Throwable) extends Exception(InBackground.message(cause), cause)
  private final class Ended extends Exception(taken)
  private val taken = "Another Plugin Studio saved in this folder and wanted nothing to start, so the updates ended here too. Press Try to go on with them."
  private final case class Doubt(folder: Option[Path], reason: String)
  private val asking = "asked-"
  private val day = 24L * 60 * 60 * 1000

  private def one(a: Path, b: Path): Boolean = a == b || Try(Files.isSameFile(a, b)).getOrElse(false)
  /** What stands in a note. It never throws. */
  private final case class Known(owner: String, request: TryRequest, folder: Path):
    def updates: Boolean = request.updates
  // Letters that are none do not hide the rest.
  private def lines(note: Path): Vector[String] = Try(String(Files.readAllBytes(note), "UTF-8").split("\n", -1).toVector).getOrElse(Vector.empty)
  private def parse(note: Path): Option[Known] = lines(note) match
    case Vector(owner, id, turn, route, updates, folder, path) if route.nonEmpty =>
      Try(Known(owner, TryRequest(id, Path.of(path), turn.toLong, updates.toBoolean, route), Path.of(folder))).toOption.filter(_.folder.isAbsolute)
    case _ => None
  /** The folder that a damaged note still names. */
  private def place(note: Path): Option[Path] = lines(note).lift(5).flatMap(text => Try(Path.of(text)).toOption).filter(folder => folder.isAbsolute && Files.isDirectory(folder))
  /** The earlier note counts until this one is complete. */
  private def write(note: Path, owner: String, made: TryRequest, folder: Path): Unit =
    Files.createDirectories(note.getParent)
    val temp = Files.createTempFile(note.getParent, ".", ".tmp")
    try
      Files.writeString(temp, Vector(owner, made.id, made.turn, made.route, made.updates, folder, made.folder).mkString("\n"))
      Files.move(temp, note, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    finally { Files.deleteIfExists(temp); () }

  /** Where a trial goes, as the person agreed to it. It never changes while the trial lasts. */
  private[Updates] final case class Route(to: PluginTry.Target, follows: Boolean)
  private final class Replaced extends Exception("Another aivrelon stands in its place now. Try again.")

  /** Only the thread that writes the requests calls `send` and `withdraw`. */
  private[Updates] final class Trial(val folder: Path, val note: Path, val route: Option[Route]):
    /** The person does not want it any more. */
    @volatile var over = false
    @volatile var last = Option.empty[TryRequest]
    /** Its note was written, so without the note somebody else has taken it back. */
    @volatile var noted = false
    /** One name for all versions of this trial, until something of it was taken back: that ends the name for good. */
    @volatile private[Updates] var name = PluginTry.route()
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
        write(note, PluginWriting.here, made, folder)
        noted = true
        last = Some(made))
    }
    def withdraw(requests: PluginTry): Unit = last.foreach { request =>
      requests.withdraw(request)
      last = None
      name = PluginTry.route()
    }
