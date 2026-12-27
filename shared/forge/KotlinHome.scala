package forge

import java.io.File
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** The Kotlin compiler of this computer. `kotlinc` is a script: Windows cannot start it from a folder with spaces in its path,
  * such as the install folder of IntelliJ IDEA. So aivrelon runs the compiler that JetBrains ships, from its `lib` folder.
  */
object KotlinHome:
  /** The `lib` folder of a Kotlin compiler, found in this order: `.tools` beside aivrelon, the PATH, then IntelliJ IDEA installs. */
  lazy val lib: Option[Path] = libs.find(folder => Files.isRegularFile(folder.resolve("kotlin-compiler.jar")))

  /** The command that compiles with these arguments. Without a compiler the plain `kotlinc` is tried, as before. */
  def compile(args: Seq[String]): Vector[String] =
    KotlinCommand.build(lib, javaExe, args).toVector

  private val javaExe: String =
    Path.of(System.getProperty("java.home"), "bin", if PlatformTools.windows then "java.exe" else "java").toString

  private def libs: Vector[Path] =
    val tools = Vector(sys.env.get("AIVRELON_HOME"), Option(System.getProperty("user.dir"))).flatten
      .map(home => Path.of(home, ".tools", "kotlinc", "lib"))
    // A PATH folder ends in `bin`, and the compiler's `lib` is beside it.
    val path = Option(System.getenv("PATH")).getOrElse("").split(java.io.File.pathSeparator).toVector
      .flatMap(folder => Try(Option(Path.of(folder).getParent).map(_.resolve("lib"))).toOption.flatten)
    tools ++ path ++ ideaHomes.map(_.resolve("plugins").resolve("Kotlin").resolve("kotlinc").resolve("lib"))

  /** Folders of IntelliJ IDEA installs. Windows lists them in its uninstall entries, so an install on another drive is found too. */
  private def ideaHomes: Vector[Path] =
    if PlatformTools.windows then
      val registered = Try {
        val script = "Get-ItemProperty 'HKLM:\\Software\\Microsoft\\Windows\\CurrentVersion\\Uninstall\\*','HKCU:\\Software\\Microsoft\\Windows\\CurrentVersion\\Uninstall\\*' -ErrorAction SilentlyContinue | " +
          "Where-Object { $_.DisplayName -like 'IntelliJ IDEA*' } | ForEach-Object { $_.InstallLocation }"
        val process = ProcessBuilder("powershell", "-NoProfile", "-Command", script).redirectErrorStream(true).start()
        val output = scala.io.Source.fromInputStream(process.getInputStream, "UTF-8").getLines().toVector
        process.waitFor()
        output
      }.getOrElse(Vector.empty)
      val programs = Vector(sys.env.get("ProgramFiles"), Some(sys.props("user.home") + "\\AppData\\Local\\Programs"))
        .flatten.map(Path.of(_))
      val installed = programs.flatMap { root =>
        val jetbrains = root.resolve("JetBrains")
        Try(Files.list(jetbrains).iterator().asScala.toVector).getOrElse(Vector.empty)
          .filter(_.getFileName.toString.startsWith("IntelliJ IDEA"))
      } ++ programs.flatMap(root => Try(Files.list(root).iterator().asScala.toVector).getOrElse(Vector.empty))
        .filter(_.getFileName.toString.startsWith("IntelliJ IDEA"))
      (registered.map(_.trim).filter(_.nonEmpty).map(Path.of(_)) ++ installed).distinct.toVector
    else if PlatformTools.mac then
      Try(Files.list(Path.of("/Applications")).iterator().asScala.toVector.filter(_.getFileName.toString.startsWith("IntelliJ IDEA")))
        .getOrElse(Vector.empty).map(_.resolve("Contents"))
    else Vector.empty

/** The command line for a compiler, given where its library is. Separate from KotlinHome so it can be tested. */
object KotlinCommand:
  def build(lib: Option[Path], java: String, args: Seq[String]): Seq[String] = lib match
    case Some(folder) => Seq(java, "-cp", folder.toString + File.separator + "*", "org.jetbrains.kotlin.cli.jvm.K2JVMCompiler") ++ args
    case None => Seq("kotlinc") ++ args
