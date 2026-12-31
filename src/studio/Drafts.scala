package studio

import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.util.{Try, Using}

/** Words that were not sent yet, each kind in its own file: the settings of the system cut a long text. Each window has one
  * of its own: it knows what the window has seen, so a field that nobody touched never replaces what another window wrote.
  */
final class Drafts(folder: Path):
  import Drafts.Seen
  private var seen = Map.empty[String, Seen]
  private def file(name: String): Path = folder.resolve(name + ".txt")
  def read(name: String): String = Try(Files.readString(file(name))).getOrElse("")

  /** For a field of this window. */
  def open(name: String): String =
    val text = read(name)
    seen += name -> Seen(text, text)
    text
  /** What stands in that field now. What another window wrote meanwhile stays before it. False when the disk did not take
    * it.
    */
  def keep(name: String, text: String): Boolean = seen.get(name) match
    case Some(last) if last.field == text => true
    case last => Try(alone {
      val now = read(name)
      val others = last match
        case Some(known) if now != known.disk => now
        case Some(known) => known.others
        case None => ""
      val all = if text.isBlank then others else if others.isBlank then text else Drafts.join(others, text)
      put(name, all)
      seen += name -> Seen(text, all, others)
    }).isSuccess
  /** Words that come back to a field that is not on the page. */
  def add(name: String, text: String): Boolean = Try(alone(put(name, Drafts.join(text, read(name))))).isSuccess
  /** They are not needed any more, whoever wrote them. */
  def forget(name: String): Boolean =
    seen -= name
    Try(alone(put(name, ""))).isSuccess

  private def put(name: String, text: String): Unit =
    if text.isBlank then Files.deleteIfExists(file(name)): Unit
    else if text != read(name) then
      Workspace.replace(file(name), text.getBytes("UTF-8"), Option.when(Files.exists(file(name)))(Files.readAllBytes(file(name))), folder)
  /** Two windows may close at the same moment. */
  private def alone[A](work: => A): A = Drafts.synchronized {
    Files.createDirectories(folder)
    Using.resource(FileChannel.open(folder.resolve(".lock"), StandardOpenOption.CREATE, StandardOpenOption.WRITE)) { channel =>
      channel.lock()
      work
    }
  }

object Drafts:
  /** The field and the file as this window knows them, and what of the file came from another window. */
  private final case class Seen(field: String, disk: String, others: String = "")
  /** The draft of a plugin, by its folder. */
  def of(folder: Path): String = "plugin-" + java.util.UUID.nameUUIDFromBytes(folder.toString.getBytes("UTF-8"))
  /** Words that come back stand before those that were typed meanwhile: nothing of either is lost, and nothing is there
    * twice.
    */
  def join(back: String, typed: String): String =
    def there = typed.trim.startsWith(back.trim) || s"\n\n${typed.trim}\n\n".contains(s"\n\n${back.trim}\n\n")
    if typed.isBlank then back else if back.isBlank || there then typed else back + "\n\n" + typed
