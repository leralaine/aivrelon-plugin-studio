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

/** Which installation somebody saw, and one word for its programs at that moment. What is agreed or switched later is
  * about exactly these.
  */
case class PluginSeen(generation: Option[String] = None, programs: String = "")

case class InstalledPlugin(
  folder: String,
  dir: Path,
  manifest: Option[PluginManifest],
  state: PluginState,
  seen: PluginSeen = PluginSeen()
)

/** A checked copy that waits for the user's answer. */
final class PreparedPlugin private[forge] (
  val manifest: PluginManifest,
  val replaces: Option[PluginManifest],
  /** Where the checked copy lies until it is installed or discarded. */
  val dir: Path,
  /** Where the copy was really taken from, whatever a link in the path leads to later. */
  private[forge] val origin: Path,
  /** Grows with the moment when a copy was begun, so an older one never takes the place of a newer one quietly. */
  private[forge] val number: Long,
  /** The installation that it was compared with. */
  private[forge] val over: Option[String],
  /** What was checked, file by file: the user agrees to this and to nothing that is written there later. */
  private[forge] val files: Map[String, String]
)

/** What became of an update that needs no question. */
enum QuietUpdate:
  case Installed

  /** A newer copy is in place already. */
  case Superseded

  /** Plugin Studio took it back in time. */
  case Withdrawn

  /** The user has to agree first. */
  case Ask

final class PluginError(val problems: Vector[PluginProblem]) extends Exception(problems.mkString("\n"))

/** Plugin Studio tells here that it is writing several files of a plugin that belong together: a copy made at that
  * moment would be a version that never was. The mark lies beside the plugins of aivrelon and not among the files of
  * the author. It holds the program that made it. One that stays after its program has ended, or after a save that
  * could neither finish nor go back, says that the files may not fit together: nothing is installed from there until
  * the author has looked at them.
  */
final class PluginWriting(home: Path):
  import PluginWriting.*
  private val marks = home.resolve("saving")

  /** Nothing is written when the mark cannot be made. It goes only when the result is `whole`. */
  def during[A](folder: Path, whole: A => Boolean = (_: A) => true)(work: => A): A =
    Files.createDirectories(marks)
    val mark = marks.resolve(key(folder) + "@" + java.util.UUID.randomUUID)
    Files.writeString(mark, here, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)
    var good = false
    try
      val result = work
      good = whole(result)
      result
    finally
      if good then Files.deleteIfExists(mark)
      // The program goes on, but not with this save.
      else Files.writeString(mark, half)

  /** Somebody is writing at this very moment. */
  def busy(folder: Path): Boolean = states(folder).contains(true)

  /** A save did not come to its end, and nobody has looked at the files since. */
  def unfinished(folder: Path): Boolean = states(folder).contains(false)

  /** The saves that did not come to their end, each by its own name. */
  def left(folder: Path): Set[String] = of(folder).filter(Files.exists(_)).filterNot(alive).map(_.getFileName.toString)
    .toSet

  /** The author has looked at the files and takes them as they are after the saves that were `seen`. A later one is
    * another question.
    */
  def settle(folder: Path, seen: Set[String]): Unit =
    of(folder).filter(mark => seen(mark.getFileName.toString) && !alive(mark)).foreach(Files.deleteIfExists(_))

  private def states(folder: Path): Vector[Boolean] = of(folder).filter(Files.exists(_)).map(alive)
  private def of(folder: Path): Vector[Path] =
    // A place that cannot be read is an error and not a folder without marks.
    if Files.notExists(marks) then Vector.empty
    else Using.resource(Files.newDirectoryStream(marks, key(folder) + "@*"))(_.iterator().asScala.toVector)
  private def alive(mark: Path): Boolean =
    val text = Try(Files.readString(mark)).getOrElse("")
    // An empty one is being written at this very moment.
    living(text) ||
    text.isEmpty &&
    Try(Files.getLastModifiedTime(mark).toMillis > System.currentTimeMillis() - 5000).getOrElse(false)

object PluginWriting:
  def default: PluginWriting = PluginWriting(PluginStore.defaultRoot.getParent)
  private val half = "half"
  private def key(folder: Path): String =
    val place = Try(folder.toRealPath()).getOrElse(folder.toAbsolutePath.normalize)
    java.util.UUID.nameUUIDFromBytes(place.toString.getBytes("UTF-8")).toString

  /** This program, in words that no other one has, also when it gets the same number later. */
  def here: String = owner(ProcessHandle.current)

  /** The program that wrote these words still runs. */
  def living(text: String): Boolean = text.takeWhile(_ != ' ').toLongOption
    .flatMap(number => Option(ProcessHandle.of(number).orElse(null)))
    .exists(found => found.isAlive && owner(found) == text)
  private def owner(program: ProcessHandle): String =
    s"${program.pid} ${program.info.startInstant.map[String](_.toString).orElse("")}"

/** Plugins on disk, one folder each, and what the user allowed them. */
final class PluginStore(
  val root: Path,
  prefs: Preferences,
  patience: scala.concurrent.duration.FiniteDuration = PluginStore.usualPatience
):
  import PluginStore.*
  private val writing = PluginWriting(root.toAbsolutePath.getParent)

  /** One installation at a time, also when aivrelon runs twice: the other one must not take it for an interrupted one.
    */
  private def locked[A](work: => A): A = PluginStore.synchronized(synchronized {
    if holding then work
    else
      Files.createDirectories(root)
      holding = true
      try exclusive(work)
      finally holding = false
  })
  private var holding = false
  private def exclusive[A](work: => A): A =
    Using.resource(java.nio.channels.FileChannel.open(
      root.resolveSibling(s"${root.getFileName}.lock"),
      StandardOpenOption.CREATE,
      StandardOpenOption.WRITE
    )) { channel =>
      try channel.lock()
      catch
        case error: java.io.IOException =>
          fail(s"Another aivrelon may be changing the plugins, and this one cannot make sure: ${Problems.text(error)}")
      // Another aivrelon may have switched a plugin off since. Without its answer nothing is changed.
      if prefs != null then
        try prefs.sync()
        catch
          case error: java.util.prefs.BackingStoreException =>
            fail(s"What is allowed to the plugins cannot be read now: ${Problems.text(error)}")
      work
    }

  def list: Vector[InstalledPlugin] = synchronized {
    if !Files.isDirectory(root) then Vector.empty
    else
      val all = Using.resource(Files.list(root))(_.iterator().asScala.toVector)
      val there = all.filter(dir =>
        Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) && !dir.getFileName.toString.startsWith(".")
      )
      // An interrupted installation may have left no folder of its own at all.
      val lost = all.map(_.getFileName.toString).filter(_.startsWith(unfinished)).map(name =>
        root.resolve(name.stripPrefix(unfinished))
      ).filterNot(there.contains)
      (there ++ lost).map(load(_)).sortBy(plugin => plugin.manifest.fold(plugin.folder)(_.name).toLowerCase)
  }

  /** Finishes or takes back what an interrupted installation left behind. */
  def recover(): Unit = if Files.isDirectory(root) then
    locked {
      // Plugins from before there was a list of their files: what is there now is what the user goes on with.
      list.filter(plugin => plugin.manifest.nonEmpty && seals.get(key(plugin.folder), "").isEmpty).filter(plugin =>
        consent(plugin.folder).nonEmpty && !Files.exists(note(plugin.folder))
      ).foreach(plugin =>
        Problems.ignore("It is tried again with the next start")(seals.put(
          key(plugin.folder),
          PluginFiles.adopt(plugin.dir)
        ))
      )
      def found =
        Using.resource(Files.list(root))(_.iterator().asScala.toVector).map(dir => dir -> dir.getFileName.toString)
      found.collect { case (_, name) if name.startsWith(unfinished) => name.stripPrefix(unfinished) }.foreach(id =>
        Problems.ignore("It is tried again with the next start, and until then the plugin does not run")(takeBack(id))
      )
      val day = java.time.Instant.now().minusSeconds(24 * 60 * 60)
      found.foreach { (dir, name) =>
        val id = name.stripPrefix(".old-")
        val target = root.resolve(id)
        Problems.ignore("It is tried again with the next start") {
          // Without a note the installation was finished, and only this copy was not deleted yet.
          if name.startsWith(".old-") then
            if !Files.exists(note(id)) then if Files.exists(target) then delete(dir) else Files.move(dir, target)
          // A fresh copy may belong to another window that is waiting for an answer.
          else if name.startsWith(".new-") && Files.getLastModifiedTime(dir).toInstant.isBefore(day) then delete(dir)
        }
      }
    }

  /** Lies beside the plugins from before the first step of an installation until everything about it is on the disk. It
    * holds what the user had allowed before.
    */
  private def note(id: String): Path = root.resolve(unfinished + id)
  private def begin(id: String, replacing: Boolean): Unit =
    val temp = Files.createTempFile(root, ".new-", "")
    val before = Vector(answers, trials, seals).map(_.get(key(id), null)).map(value =>
      if value == null then "-" else java.util.Base64.getEncoder.encodeToString(value.getBytes("UTF-8"))
    )
    val text = ((if replacing then "replaced" else "new") +: before).mkString("\n")
    Using.resource(java.nio.channels.FileChannel.open(temp, StandardOpenOption.WRITE)) { channel =>
      channel.write(java.nio.ByteBuffer.wrap(text.getBytes("UTF-8")))
      channel.force(true)
    }
    Files.move(temp, note(id), StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    ()

  /** The version before an unfinished installation returns, with what the user allowed it. The note goes last, so this
    * can be done again when it did not come to the end.
    */
  private def takeBack(id: String): Unit =
    val lines = Files.readAllLines(note(id)).asScala.toVector
    val (target, previous) = (root.resolve(id), root.resolve(".old-" + id))
    def aside(): Unit = if Files.exists(target, LinkOption.NOFOLLOW_LINKS) then
      // Aside instead of away: a folder with a file that cannot be deleted must not be half deleted.
      val gone = root.resolve(".new-" + java.util.UUID.randomUUID)
      Files.move(target, gone)
      Problems.ignore("It is deleted after a day")(delete(gone))
    if lines.head == "new" then aside()
    else if Files.exists(previous, LinkOption.NOFOLLOW_LINKS) then
      aside()
      Files.move(previous, target)
    Vector(answers, trials, seals).zip(lines.drop(1)).foreach { (node, value) =>
      if value == "-" then node.remove(key(id))
      else node.put(key(id), String(java.util.Base64.getDecoder.decode(value), "UTF-8"))
    }
    prefs.flush()
    Files.delete(note(id))

  /** Whatever is wrong with one plugin, the others are still there. */
  private def load(dir: Path, seeing: Boolean = true): InstalledPlugin =
    try look(dir, seeing)
    catch
      case scala.util.control.NonFatal(error) =>
        val problem = PluginProblem("", s"The files of the plugin cannot be read: ${Problems.text(error)}")
        InstalledPlugin(
          dir.getFileName.toString,
          dir,
          None,
          PluginState.Broken(Vector(problem)),
          seen(dir.getFileName.toString, None)
        )
  private def look(dir: Path, seeing: Boolean): InstalledPlugin =
    val folder = dir.getFileName.toString
    val found = Try(PluginManifest.read(dir)).getOrElse(Left(Vector(PluginProblem(
      "",
      "The plugin folder cannot be read."
    )))) match
      case Right(manifest) if manifest.id != folder =>
        Left(Vector(PluginProblem(
          "id",
          s"The folder is called \"$folder\", but the plugin is \"${manifest.id}\". Give both the same name."
        )))
      case other => other
    found match
      case _ if Files.exists(note(folder)) =>
        val problem = PluginProblem("", interrupted(folder))
        InstalledPlugin(folder, dir, found.toOption, PluginState.Broken(Vector(problem)), seen(folder, None))
      case Left(problems)  => InstalledPlugin(folder, dir, None, PluginState.Broken(problems), seen(folder, None))
      case Right(manifest) =>
        // Looked at first: what somebody writes there after that is not what is shown.
        // It reads every program, so a look that needs only the state leaves it out.
        val now = if seeing then seen(folder, Some(manifest)) else PluginSeen()
        val state = consent(manifest.id) match
          case Some(consent) if consent.covers(manifest) && !changed(manifest, dir) =>
            if consent.on then PluginState.On else PluginState.Off
          case _ => PluginState.NeedsApproval
        InstalledPlugin(folder, dir, Some(manifest), state, now)

  private def seen(id: String, manifest: Option[PluginManifest]): PluginSeen =
    PluginSeen(generation(id), manifest.fold("")(PluginFiles.look(root.resolve(id), _)))

  /** What is wrong, and only the copies that are really there. */
  private def interrupted(id: String): String =
    val first = "Its last installation was interrupted, so it does not run. "
    spare(id) match
      case Some(before) =>
        s"${first}The version before it is in $before. Start aivrelon again to bring it back, or install the plugin again."
      case None =>
        first + "There is no version before it on this computer. Install the plugin again, or remove it."

  /** Why this plugin must not start at this moment, although it was found switched on before: every start looks again,
    * also one that was put off or that follows a failure.
    */
  def barred(manifest: PluginManifest): Option[String] = synchronized {
    val now = load(root.resolve(manifest.id), seeing = false)
    now.state match
      case PluginState.On if now.manifest.contains(manifest) => None
      case PluginState.On  => Some("Another version was installed meanwhile. Open Settings → Plugins to start it.")
      case PluginState.Off => Some("It was switched off meanwhile.")
      case PluginState.Broken(problems) => Some(problems.mkString("\n"))
      case PluginState.NeedsApproval    => Some(
          (if unlisted(manifest, now.dir) then "The list of the files that aivrelon installed is gone."
           else "Its programs are not those that you agreed to.") +
            " Look at it in Settings → Plugins before it starts again."
        )
  }

  /** Its programs are not those that the user agreed to: somebody else than aivrelon has written there. */
  def changed(manifest: PluginManifest, dir: Path): Boolean =
    val seal = seals.get(key(manifest.id), "")
    seal.nonEmpty && !PluginFiles.intact(dir, manifest, seal)

  /** The list of the installed files is gone: an older aivrelon does not write one when it installs a new version. */
  def unlisted(manifest: PluginManifest, dir: Path): Boolean =
    seals.get(key(manifest.id), "").nonEmpty && Files.notExists(dir.resolve(PluginFiles.name))
  private def seals: Preferences = prefs.node("plugins-files")

  /** Which installation this is. */
  private def generation(id: String): Option[String] = PluginFiles.read(root.resolve(id)).map(_.generation)

  /** The version before, when an installation was interrupted or its folder could not be deleted yet. */
  def spare(id: String): Option[Path] =
    Some(root.resolve(".old-" + id)).filter(Files.exists(_, LinkOption.NOFOLLOW_LINKS))

  /** Something is installed under this name, also when nobody can read it. */
  def taken(id: String): Boolean = Files.exists(root.resolve(id), LinkOption.NOFOLLOW_LINKS)

  /** Copies a folder or an .aivplugin file beside the installed plugins and checks the copy. Nothing changes until
    * `install`.
    */
  def prepare(source: Path): PreparedPlugin =
    Files.createDirectories(root)
    // Not under the lock of the store: a large folder takes a while, and the switches of the plugins go on working.
    val staging = Files.createTempDirectory(root, ".new-")
    def next(): Long = synchronized {
      copies += 1
      copies
    }
    try
      val origin = place(source)
      val number =
        if Files.isDirectory(origin) then PluginStore.settled(origin, staging, writing, patience)(next())
        else if Files.isRegularFile(source) then
          val begun = next()
          unpack(source, staging)
          begun
        else fail("The file no longer exists.")
      val dir = contents(staging)
      val manifest = PluginManifest.read(dir).fold(problems => throw PluginError(problems), identity)
      manifest.jar.foreach { jar =>
        PluginBuild.update(dir, jar).left.foreach(problems => throw PluginError(problems))
        // The user agrees to what is on disk after the build.
        if PluginManifest.read(dir) != Right(manifest) then fail("Building the jar changed plugin.json.")
      }
      val over = generation(manifest.id)
      val before = PluginManifest.read(root.resolve(manifest.id)).toOption
      PreparedPlugin(manifest, before, dir, origin, number, over, PluginFiles.scan(dir))
    catch
      case NonFatal(error) =>
        Problems.ignore("What is left of it is deleted after a day")(delete(staging))
        throw error

  /** The user agreed: puts the copy in place. The previous version returns if this fails, with what the user allowed
    * it. `tried` means that Plugin Studio asked for it: later versions from the folder of the copy may come quietly. An
    * `update` leaves a plugin that is switched off switched off, whatever the new version asks for and whenever it was
    * switched off. `asked`: the question named the version that is replaced, so it must still be that one. What the
    * plugin itself has stored in its folder comes along. `turn` is the number of the request of Plugin Studio.
    */
  def install(
    plugin: PreparedPlugin,
    tried: Boolean = false,
    update: Boolean = false,
    asked: Boolean = false,
    turn: Long = 0
  ): Unit = locked {
    val id = plugin.manifest.id
    val target = root.resolve(id)
    val previous = root.resolve(".old-" + id)
    try
      if !Files.isDirectory(plugin.dir) then fail("The prepared copy is gone. Install the plugin again.")
      // What the last one left holds the only good copy, so it comes first.
      if Files.exists(note(id)) then takeBack(id)
      if asked && generation(id) != plugin.over then
        fail("Another version was installed while the question was open. Try again.")
      if PluginFiles.scan(plugin.dir) != plugin.files then
        fail("Something has changed the prepared copy after it was checked. Install the plugin again.")
      delete(previous)
      val replacing = Files.exists(target, LinkOption.NOFOLLOW_LINKS)
      val off = update && replacing && consent(id).exists(!_.on)
      // The data come first and the list after them, and it names only what came with the plugin.
      if replacing then
        PluginFiles.keep(target, plugin.dir, PluginManifest.read(target).toOption.toVector :+ plugin.manifest)
      val seal = PluginFiles.record(plugin.dir, plugin.files)
      if !PluginFiles.intact(plugin.dir, plugin.manifest, seal) then
        fail("Something has changed the prepared copy after it was checked. Install the plugin again.")
      begin(id, replacing)
      try
        if replacing then Files.move(target, previous)
        Files.move(plugin.dir, target)
        // Both are written down at once: what the user allowed and where the plugin comes from never part.
        put(id, Consent(!off, plugin.manifest.level, plugin.manifest.permissions))
        remember(id, Option.when(tried)(plugin.origin))
        seals.put(key(id), seal)
        prefs.flush()
        // From here on the new version counts, whatever happens to aivrelon.
        Files.delete(note(id))
        installed += id -> (plugin.origin, plugin.number)
        if turn > 0 then
          Problems.ignore("Then only the order within this program is known")({
            turns.put(key(id), s"$turn ${plugin.origin}".take(Preferences.MAX_VALUE_LENGTH))
            prefs.flush()
          })
      catch
        case NonFatal(error) =>
          Try(takeBack(id)).failed.foreach { second =>
            error.addSuppressed(second)
            if Files.exists(previous) then
              fail(
                s"${Problems.text(error)} The version before it could not be put back yet. It is in $previous and returns with the next start of aivrelon."
              )
          }
          throw error
      // The new version is in place. What is left of the old one goes with the next start.
      Problems.ignore("The old copy is deleted with the next start")(delete(previous))
    finally Problems.ignore("A copy that is not needed any more is deleted after a day")(discard(plugin))
  }

  /** Something newer came from the same folder already. */
  def late(plugin: PreparedPlugin, turn: Long): Boolean = synchronized {
    installed.get(plugin.manifest.id).exists((from, number) => from == plugin.origin && number > plugin.number) ||
    turn > 0 && last(turns, plugin.manifest.id, plugin.origin).exists(_ > turn)
  }

  /** Installs a new version without a question if that is still allowed at this very moment: nothing can come between
    * the last look and the installation. `Ask`: the copy waits for the user's answer. `turn` is the number of the
    * request: one that is older than what another aivrelon has installed from the same folder comes too late.
    */
  def installQuietly(
    plugin: PreparedPlugin,
    stopped: () => Boolean = () => false,
    turn: Long = 0
  ): QuietUpdate = locked {
    if stopped() then
      discard(plugin)
      QuietUpdate.Withdrawn
    // Before the question: a copy that is older than what came from the same folder is nothing to ask about.
    else if late(plugin, turn) then
      discard(plugin)
      QuietUpdate.Superseded
    else if !quiet(plugin) then QuietUpdate.Ask
    else
      install(plugin, tried = true, turn = turn)
      QuietUpdate.Installed
  }

  /** The user said no. What Plugin Studio asked for before that moment gets the same answer, in every aivrelon. */
  def decline(plugin: PreparedPlugin): Unit = locked {
    refusals.put(
      key(plugin.manifest.id),
      s"${System.currentTimeMillis()} ${plugin.origin}".take(Preferences.MAX_VALUE_LENGTH)
    )
    prefs.flush()
    discard(plugin)
  }

  /** Whether the user has refused this plugin from this folder after the request with this number was made. */
  def declined(id: String, source: Path, turn: Long): Boolean =
    turn > 0 && locked(last(refusals, id, place(source))).exists(_ >= turn)

  private def turns: Preferences = prefs.node("plugins-turns")
  private def refusals: Preferences = prefs.node("plugins-declined")

  /** The number that is written down for this plugin, when it was about the same folder. */
  private def last(from: Preferences, id: String, origin: Path): Option[Long] =
    from.get(key(id), "").split(" ", 2) match
      case Array(number, folder)
          if s"$number $origin".take(Preferences.MAX_VALUE_LENGTH) == s"$number $folder" => number.toLongOption
      case _ => None

  private var copies = 0L

  /** The copy that was installed last, by the id of the plugin: its folder and its number. */
  private var installed = Map.empty[String, (Path, Long)]

  def discard(plugin: PreparedPlugin): Unit = synchronized {
    val staging = root.relativize(plugin.dir).getName(0)
    if staging.toString.startsWith(".new-") then delete(root.resolve(staging))
  }

  /** Remembers what the user agreed to and turns the plugin on. `plugin` is what the user saw: when something else is
    * there now, the answer does not count.
    */
  def approve(plugin: InstalledPlugin): Unit = locked {
    val dir = root.resolve(plugin.folder)
    val manifest = PluginManifest.read(dir).toOption.filter(found => plugin.manifest.contains(found))
      .getOrElse(fail("The plugin has just changed. Look at it again."))
    // Sealed first and compared after that: from here on only the files that the user was asked about are allowed.
    val known = seals.get(key(manifest.id), "")
    val listed = known.nonEmpty && PluginFiles.sealedBy(dir, known)
    val same = listed && PluginFiles.intact(dir, manifest, known)
    if seen(plugin.folder, Some(manifest)) != plugin.seen then fail("The plugin has just changed. Look at it again.")
    val before = PluginFiles.saved(dir)
    val seal = if same then known else if listed then PluginFiles.agree(dir, manifest) else PluginFiles.adopt(dir)
    if PluginFiles.look(dir, manifest) != plugin.seen.programs then
      // The list returns as it was: it still tells which files came with the plugin.
      if !same then PluginFiles.restore(dir, before)
      fail("The plugin has just changed. Look at it again.")
    seals.put(key(manifest.id), seal)
    put(manifest.id, Consent(true, manifest.level, manifest.permissions))
    prefs.flush()
  }

  /** Whether this copy may replace the installed version without a question: the plugin is there, works and is on, the
    * new one asks for nothing more and runs no other programs, and the user already agreed to try it from this very
    * folder.
    */
  def quiet(plugin: PreparedPlugin): Boolean = synchronized {
    val id = plugin.manifest.id
    val now = Option.when(Files.isDirectory(root.resolve(id)))(load(root.resolve(id)))
    now.exists(found =>
      found.state == PluginState.On &&
        found.manifest.exists(old =>
          PluginDelivery.starts(plugin.manifest).forall(PluginDelivery.starts(old).contains)
        )
    ) && consent(id).exists(_.covers(plugin.manifest)) && trials.get(key(id), "") == plugin.origin.toString
  }

  /** Whether the installed plugin is on, and the folder of Plugin Studio that it came from. None: nobody was asked. */
  // Not synchronized: the window asks, and it does not wait for an installation. The settings are safe by themselves.
  def allowed(id: String): Option[(Boolean, Option[String])] =
    consent(id).map(found => (found.on, Option(trials.get(key(id), "")).filter(_.nonEmpty)))

  private def trials: Preferences = prefs.node("plugins-tried")
  private def place(folder: Path): Path = Try(folder.toRealPath()).getOrElse(folder.toAbsolutePath.normalize)
  private def remember(id: String, tried: Option[Path]): Unit =
    tried.map(_.toString).filter(_.length <= Preferences.MAX_VALUE_LENGTH) match
      case Some(folder) => trials.put(key(id), folder)
      case None         => trials.remove(key(id))

  /** Whether the user already agreed to this much for the plugin `id`. */
  def covers(id: String, level: PluginLevel, permissions: Set[PluginPermission]): Boolean =
    consent(id).exists(found => permissions.subsetOf(found.permissions) && level.ordinal <= found.level.ordinal)

  def turn(id: String, on: Boolean): Unit = locked {
    if Files.exists(note(id)) then fail("Its last installation was interrupted. Start aivrelon again first.")
    consent(id).foreach { found =>
      put(id, found.copy(on = on))
      prefs.flush()
    }
  }

  /** The switch on the card of `plugin`: it is about the version that the card shows. */
  def turn(plugin: InstalledPlugin, on: Boolean): Unit = locked {
    same(plugin)
    turn(plugin.folder, on)
  }

  /** Which installation there is now: a question about it is about no other one. */
  def installation(id: String): Option[String] = generation(id)

  /** Fails when another version was installed since `plugin` was prepared, before anything of the new one is stopped.
    * `install` looks again.
    */
  def still(plugin: PreparedPlugin): Unit = still(plugin, plugin.over)

  /** The same for a question that was put before the copy was made. */
  def still(plugin: PreparedPlugin, over: Option[String]): Unit =
    if plugin.over != over || generation(plugin.manifest.id) != over then
      fail("Another version was installed while the question was open. Try again.")
  def still(plugin: InstalledPlugin): Unit = same(plugin)
  private def same(plugin: InstalledPlugin): Unit =
    if generation(plugin.folder) != plugin.seen.generation then
      fail("Another version was installed meanwhile. Look at it again.")

  /** The user does not want what the versions before left aside. `shown` are the files of the question. */
  def clearSpared(plugin: InstalledPlugin, shown: Map[String, String]): Unit = locked {
    require(plugin.dir.getParent == root, "Not a plugin folder")
    same(plugin)
    if PluginFiles.sparedNow(plugin.dir) != shown then
      fail("The old files have changed since the question. Look at them again.")
    val place = plugin.dir.resolve(PluginFiles.aside)
    if Files.isDirectory(place, LinkOption.NOFOLLOW_LINKS) then delete(place)
  }

  def remove(plugin: InstalledPlugin): Unit = locked {
    require(plugin.dir.getParent == root, "Not a plugin folder")
    same(plugin)
    // The version before an interrupted installation goes too: nothing of the plugin is wanted.
    delete(root.resolve(".old-" + plugin.folder))
    delete(plugin.dir)
    Files.deleteIfExists(note(plugin.folder))
    answers.remove(key(plugin.folder))
    remember(plugin.folder, None)
    Vector(seals, turns).foreach(_.remove(key(plugin.folder)))
    prefs.flush()
  }

  private def answers: Preferences = prefs.node("plugins")
  private def key(id: String): String = id.take(Preferences.MAX_KEY_LENGTH)
  private def put(id: String, consent: Consent): Unit =
    answers.put(
      key(id),
      Seq(
        if consent.on then "on" else "off",
        consent.level.toString,
        consent.permissions.map(_.key).toVector.sorted.mkString(",")
      ).mkString("|")
    )
  private def consent(id: String): Option[Consent] = answers.get(key(id), "").split("\\|", -1) match
    case Array(on, level, permissions) =>
      PluginLevel.values.find(_.toString == level).map(level =>
        Consent(on == "on", level, PluginPermission.values.filter(p => permissions.split(",").contains(p.key)).toSet)
      )
    case _ => None

object PluginStore:
  private val maxFiles = 5000
  private val maxBytes = 200L * 1024 * 1024
  private val skipped = Set(".git", ".DS_Store", "__MACOSX", "__pycache__", PluginFiles.name, PluginFiles.aside)

  /** The files that Plugin Studio writes before it renames them. */
  private def halfWritten(name: String): Boolean = name.startsWith(".aivrelon-studio-") && name.endsWith(".tmp")

  private val unfinished = ".installing-"

  /** What nobody installs, builds or checks, wherever it lies. */
  def left(name: String): Boolean = skipped(name) || packed(name) || halfWritten(name)
  private[forge] val usualPatience = scala.concurrent.duration.DurationInt(5).seconds

  /** What a copy of this folder would hold, without reading the files. */
  private def look(folder: Path): Map[String, (Long, java.nio.file.attribute.FileTime, String)] =
    val found = scala.collection.mutable.HashMap.empty[String, (Long, java.nio.file.attribute.FileTime, String)]
    Files.walkFileTree(
      folder,
      new SimpleFileVisitor[Path]:
        override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
          if dir != folder && skipped(dir.getFileName.toString) then FileVisitResult.SKIP_SUBTREE
          else FileVisitResult.CONTINUE
        override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
          if !left(file.getFileName.toString) then
            found(folder.relativize(file).toString) = (info.size, info.lastModifiedTime, String.valueOf(info.fileKey))
          if found.size > maxFiles then FileVisitResult.TERMINATE else FileVisitResult.CONTINUE
        override def visitFileFailed(file: Path, error: java.io.IOException): FileVisitResult = FileVisitResult.CONTINUE
    )
    found.toMap

  /** Copies the folder at a moment when nothing in it changes: half of a save is a version that never was. Returns what
    * `begin` gave when the copying that counts began. A folder that does not rest is not copied at all.
    */
  private[forge] def settled[A](
    source: Path,
    target: Path,
    writing: PluginWriting,
    patience: scala.concurrent.duration.FiniteDuration = usualPatience
  )(begin: => A): A =
    val end = System.nanoTime() + patience.toNanos
    @scala.annotation.tailrec
    def attempt(count: Int): A =
      if writing.unfinished(source) then
        fail(
          "Plugin Studio could not finish saving this folder, so its files may not fit together. Open the plugin in Plugin Studio and look at it first."
        )
      val late = count > 1 && System.nanoTime() > end
      if writing.busy(source) then
        if late then fail("Plugin Studio is still writing files into this folder. Try again in a moment.")
        Thread.sleep(50)
        attempt(count + 1)
      else
        val begun = begin
        val before = look(source)
        val made = Try(copyFolder(source, target))
        // What was read is compared with what is there now: a program may put the old time of a file back.
        val other = made.toOption.flatMap(_ =>
          before.keys.find(name => Try(Files.mismatch(source.resolve(name), target.resolve(name))).getOrElse(0L) != -1L)
        )
        val after = look(source)
        val moved = other.orElse(
          (before.keySet ++ after.keySet).toVector.sorted.find(name => before.get(name) != after.get(name))
        )
        // A save that failed meanwhile may have left files that do not fit together, however quiet they lie there.
        if moved.isEmpty && !writing.busy(source) && !writing.unfinished(source) then
          made.get
          begun
        else if late && !writing.unfinished(source) then
          fail(
            s"The folder is still changing${moved.fold("")(name => s" (\"$name\")")}, so nothing was taken. Try again when it is at rest."
          )
        else
          Using.resource(Files.list(target))(_.iterator().asScala.toVector).foreach(delete)
          Thread.sleep(100)
          attempt(count + 1)
    attempt(1)

  /** A finished plugin that lies among the files of a plugin. It is not a part of it. */
  def packed(name: String): Boolean =
    Vector(".aivplugin", ".aivpackage").exists(name.toLowerCase(java.util.Locale.ROOT).endsWith)

  def defaultRoot: Path = Path.of(System.getProperty("user.home"), ".aivrelon", "plugins")

  private case class Consent(on: Boolean, level: PluginLevel, permissions: Set[PluginPermission]):
    def covers(manifest: PluginManifest): Boolean = manifest.permissions.subsetOf(permissions) &&
      manifest.level.ordinal <= level.ordinal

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
    if !Files.isRegularFile(source.resolve(PluginManifest.fileName)) then
      fail("There is no plugin.json in this folder.")
    val budget = Budget()
    Files.walkFileTree(
      source,
      new SimpleFileVisitor[Path]:
        override def preVisitDirectory(dir: Path, info: BasicFileAttributes): FileVisitResult =
          if dir != source && skipped(dir.getFileName.toString) then FileVisitResult.SKIP_SUBTREE
          else
            Files.createDirectories(target.resolve(source.relativize(dir).toString))
            FileVisitResult.CONTINUE
        override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
          if !left(file.getFileName.toString) then
            if !info.isRegularFile then
              fail(s"\"${source.relativize(file)}\" is a link. Replace it with the real file.")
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
    try
      Using.resource(ZipInputStream(Files.newInputStream(archive))) { zip =>
        Iterator.continually(zip.getNextEntry).takeWhile(_ != null).foreach { entry =>
          entries += 1
          budget.file()
          val name = entry.getName
          val parts = name.stripSuffix("/").split("/", -1).toVector
          if name.contains("\\") || name.contains(":") || name.contains(0.toChar) ||
            parts.exists(part => part.isEmpty || part == "." || part == "..")
          then
            fail(s"The file contains an unsafe path: \"${name.take(80)}\".")
          if !parts.exists(skipped) then
            val file = target.resolve(name).normalize()
            if !file.startsWith(target) then fail(s"The file contains an unsafe path: \"${name.take(80)}\".")
            if entry.isDirectory then Files.createDirectories(file)
            else
              Files.createDirectories(file.getParent)
              Using.resource(Files.newOutputStream(file, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)) {
                out =>
                  Iterator.continually(zip.read(buffer)).takeWhile(_ >= 0).foreach { count =>
                    budget.add(count)
                    out.write(buffer, 0, count)
                  }
              }
        }
      }
    catch
      case error: java.util.zip.ZipException => fail("The file is damaged: " + error.getMessage)
      case _: java.io.EOFException           => fail("The file is damaged: it ends too early.")
      case error: FileAlreadyExistsException =>
        fail(s"The file contains \"${target.relativize(Path.of(error.getFile))}\" twice.")
    if entries == 0 then fail("This is not an .aivplugin file.")

  /** Archives made in Finder or Explorer often hold one folder with everything inside. */
  private def contents(dir: Path): Path =
    if Files.exists(dir.resolve(PluginManifest.fileName)) then dir
    else
      Using.resource(Files.list(dir))(_.iterator().asScala.toVector) match
        case Vector(only) if Files.isDirectory(only) => only
        case _                                       => dir

  def delete(path: Path): Unit =
    if Files.exists(path, LinkOption.NOFOLLOW_LINKS) then
      Files.walkFileTree(
        path,
        new SimpleFileVisitor[Path]:
          override def visitFile(file: Path, info: BasicFileAttributes): FileVisitResult =
            if PlatformTools.windows then
              Problems.ignore("The file is removed even when it was marked read only")(Files.setAttribute(
                file,
                "dos:readonly",
                false
              ))
            Files.delete(file)
            FileVisitResult.CONTINUE
          override def postVisitDirectory(dir: Path, error: java.io.IOException): FileVisitResult =
            if error != null then throw error
            Files.delete(dir)
            FileVisitResult.CONTINUE
      )
    ()
