package studio

import java.nio.file.{Files, Path}
import scala.util.Try

/** Words that were not sent yet, each kind in its own file: the settings of the system cut a long text. */
final class Drafts(folder: Path):
  private def file(name: String): Path = folder.resolve(name + ".txt")
  def read(name: String): String = Try(Files.readString(file(name))).getOrElse("")
  /** False when the disk did not take it. */
  def write(name: String, text: String): Boolean = Try {
    if text.isBlank then Files.deleteIfExists(file(name))
    else if text != read(name) then
      Files.createDirectories(folder)
      Workspace.replace(file(name), text.getBytes("UTF-8"), Option.when(Files.exists(file(name)))(Files.readAllBytes(file(name))), folder)
  }.isSuccess

object Drafts:
  /** The draft of a plugin, by its folder. */
  def of(folder: Path): String = "plugin-" + java.util.UUID.nameUUIDFromBytes(folder.toString.getBytes("UTF-8"))
  /** Words that come back stand before those that were typed meanwhile: nothing of either is lost. */
  def join(back: String, typed: String): String =
    if typed.isBlank || typed.trim == back.trim then back else if back.isBlank then typed else back + "\n\n" + typed
