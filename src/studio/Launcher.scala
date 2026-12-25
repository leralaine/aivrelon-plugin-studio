package studio

import forge.{PlatformTools, PluginTry}
import java.nio.file.{Files, Path}
import scala.util.Try

/** Finds aivrelon and opens it. */
final class Launcher(requests: PluginTry, chosen: () => Option[Path]):
  def program: Option[Path] = chosen().orElse(requests.app).orElse(usual.find(Files.isRegularFile(_)))
  private def usual: Vector[Path] =
    if PlatformTools.mac then Vector(Path.of("/Applications"), Path.of(System.getProperty("user.home"), "Applications")).map(_.resolve("aivrelon.app/Contents/MacOS/aivrelon"))
    else if PlatformTools.windows then Option(System.getenv("LOCALAPPDATA")).toVector.map(Path.of(_, "aivrelon", "aivrelon.exe"))
    else Vector(Path.of("/opt/aivrelon/bin/aivrelon"), Path.of("/usr/bin/aivrelon"))

  def running(program: Path): Boolean =
    ProcessHandle.allProcesses().anyMatch(process => process.info().command().map(command => Try(Path.of(command) == program).getOrElse(false)).orElse(false))

  /** Opening it twice would give a second window on Windows. On Mac the window comes forward. */
  def open(program: Path): Unit =
    if PlatformTools.mac then
      val app = Iterator.iterate(program)(_.getParent).takeWhile(_ != null).find(_.toString.endsWith(".app")).getOrElse(program)
      ProcessBuilder("/usr/bin/open", app.toString).start()
    else if !running(program) then ProcessBuilder(program.toString).directory(program.getParent.toFile).start()

object Launcher:
  /** What the user picked in the file dialog: on Mac an application is a folder. */
  def fromChoice(choice: Path): Option[Path] =
    val inside = choice.resolve("Contents/MacOS/aivrelon")
    if Files.isRegularFile(inside) then Some(inside) else Option.when(Files.isRegularFile(choice))(choice)
