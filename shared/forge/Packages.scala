package forge

import com.google.gson.{GsonBuilder, JsonArray, JsonObject, JsonParser}
import java.io.{InputStream, RandomAccessFile}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.*
import java.security.MessageDigest
import java.time.LocalDateTime
import java.util.zip.{CRC32, ZipEntry, ZipFile, ZipOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** A version of the plugin API that something needs: `1.4` works with every 1.x from 1.4 on. */
case class ApiVersion(major: Int, minor: Int):
  override def toString: String = s"$major.$minor"

  /** Whether this need is met by `current`: the same major number and a minor that is not newer. */
  def fits(current: ApiVersion = ApiVersion.current): Boolean = major == current.major && minor <= current.minor

object ApiVersion:
  def current: ApiVersion = ApiVersion(aivrelon.plugin.Api.major, aivrelon.plugin.Api.minor)
  private val pattern = "(\\d{1,4})\\.(\\d{1,4})(?:\\.\\d{1,4})?".r
  def parse(text: String): Option[ApiVersion] = text.trim match
    case pattern(major, minor) => Some(ApiVersion(major.toInt, minor.toInt))
    case _                     => None

  /** Why this aivrelon cannot use something that needs `needed`, or None when it can. */
  def problem(needed: ApiVersion, current: ApiVersion = ApiVersion.current): Option[String] =
    if needed.fits(current) then None
    else if needed.major != current.major then
      Some(s"It is made for the plugin API ${needed.major}, this aivrelon has ${current.major}.")
    else Some(s"It needs the plugin API $needed, this aivrelon has $current. Update aivrelon first.")

/** What a package says about itself: `aivpackage.json` at the top of the archive. */
case class PackageManifest(
  kind: String,
  id: String,
  version: String,
  api: ApiVersion,
  systems: Vector[String],
  files: Int,
  size: Long,
  /** Files under `files/` that are programs: their executable bit is set when they are unpacked (packs of tools). */
  executable: Vector[String] = Vector.empty
):
  /** A package without a list of systems works on all of them. */
  def supports(system: String): Boolean = systems.isEmpty || systems.contains(system)

/** How much one package may unpack into. Packs of tools may be given more than plugins. */
case class PackageLimits(files: Int = 5000, bytes: Long = 200L * 1024 * 1024, archive: Long = 200L * 1024 * 1024)

/** The delivery format of aivrelon: one zip archive with `aivpackage.json` and the contents under `files/`, and its
  * SHA-256 published beside it. Plugins come this way from the catalog, and so may packs later. Reading checks the
  * digest, the limits and every path before a byte is written; see docs/plugins/packages.md.
  */
object Packages:
  val manifestName = "aivpackage.json"
  val folder = "files/"
  val extension = ".aivpackage"

  /** The format of the archive itself. A newer one needs a newer aivrelon. */
  val format = 1
  val kinds: Vector[String] = Vector("plugin", "pack")

  /** Never packed: litter of systems, editors and tools, and the records aivrelon itself writes beside a plugin. */
  val skipped: Set[String] = Set(
    ".git",
    ".DS_Store",
    "__MACOSX",
    "__pycache__",
    ".venv",
    "node_modules",
    "Thumbs.db",
    ".idea",
    PluginSource.recordFile,
    ".package.json"
  )

  /** Whether a path (with `/`) is left out of a package. */
  def skips(name: String): Boolean = name.split('/').exists(skipped)
  private val hexPattern = "[0-9a-f]{64}".r

  /** Files keep this time, so the same contents always give the same archive and the same digest. */
  private val time = LocalDateTime.of(2000, 1, 1, 0, 0)

  def validDigest(text: String): Boolean = hexPattern.matches(text)

  def sha256(bytes: Array[Byte]): String = hex(MessageDigest.getInstance("SHA-256").digest(bytes))

  def sha256(file: Path): String =
    val digest = MessageDigest.getInstance("SHA-256")
    Using.resource(Files.newInputStream(file)) { in =>
      val buffer = new Array[Byte](65536)
      Iterator.continually(in.read(buffer)).takeWhile(_ >= 0).foreach(count => digest.update(buffer, 0, count))
    }
    hex(digest.digest())

  private def hex(bytes: Array[Byte]): String = java.util.HexFormat.of().formatHex(bytes)

  /** The line of a `.sha256` file, as `sha256sum` writes it. */
  def digestLine(digest: String, name: String): String = s"$digest  $name\n"

  /** The files of a folder in the order they are packed: sorted, with `/`, without the usual litter. A link stops it.
    */
  def contents(dir: Path): Vector[String] =
    val root = dir.toAbsolutePath.normalize
    Using.resource(Files.walk(root))(_.iterator().asScala.toVector).filter(_ != root).flatMap { file =>
      val relative = root.relativize(file).iterator().asScala.map(_.toString).toVector
      if skips(relative.mkString("/")) then None
      else if Files.isSymbolicLink(file) then throw PackageError(s"\"${relative.mkString("/")}\" is a link.")
      else Option.when(Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS))(relative.mkString("/"))
    }.sorted

  /** Packs `names` (paths with `/`, by default every file of `dir`) into a package; `executable` are the programs among
    * them. Without `compress` every file is stored as it is: such an archive is the same, byte for byte, on every
    * computer and with every zlib, so its digest can be written down before it is built.
    */
  def write(
    dir: Path,
    kind: String,
    id: String,
    version: String,
    api: ApiVersion,
    systems: Vector[String],
    names: Vector[String] = Vector.empty,
    executable: Set[String] = Set.empty,
    compress: Boolean = false
  ): Array[Byte] =
    val chosen = (if names.isEmpty then contents(dir) else names.filterNot(skips)).distinct.sorted
    val files = chosen.map { name =>
      val file = dir.resolve(name)
      if Files.isSymbolicLink(file) || !Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS) then
        throw PackageError(s"\"$name\" is not a plain file.")
      name -> Files.readAllBytes(file)
    }
    val programs = chosen.filter(executable).toVector
    val manifest =
      PackageManifest(kind, id, version, api, systems, files.size, files.map(_._2.length.toLong).sum, programs)
    val out = java.io.ByteArrayOutputStream()
    Using.resource(ZipOutputStream(out, UTF_8)) { zip =>
      def put(name: String, bytes: Array[Byte]): Unit =
        val entry = ZipEntry(name)
        entry.setTimeLocal(time)
        if !compress then
          val crc = CRC32()
          crc.update(bytes)
          entry.setMethod(ZipEntry.STORED)
          entry.setSize(bytes.length.toLong)
          entry.setCompressedSize(bytes.length.toLong)
          entry.setCrc(crc.getValue)
        zip.putNextEntry(entry)
        zip.write(bytes)
        zip.closeEntry()
      if compress then zip.setLevel(9)
      put(manifestName, (manifestJson(manifest) + "\n").getBytes(UTF_8))
      files.foreach((name, bytes) => put(folder + name, bytes))
    }
    out.toByteArray

  def manifestJson(manifest: PackageManifest): String =
    val json = JsonObject()
    json.addProperty("format", format)
    json.addProperty("kind", manifest.kind)
    json.addProperty("id", manifest.id)
    json.addProperty("version", manifest.version)
    json.addProperty("api", manifest.api.toString)
    val systems = JsonArray()
    manifest.systems.foreach(systems.add)
    json.add("systems", systems)
    json.addProperty("files", manifest.files)
    json.addProperty("size", manifest.size)
    // Only when there are programs, so the packages of plugins keep their bytes.
    if manifest.executable.nonEmpty then
      val programs = JsonArray()
      manifest.executable.foreach(programs.add)
      json.add("executable", programs)
    GsonBuilder().setPrettyPrinting().disableHtmlEscaping().create().toJson(json)

  def parseManifest(text: String): Either[String, PackageManifest] =
    Try(JsonParser.parseString(text).getAsJsonObject).toOption.toRight(s"$manifestName is not a JSON object.")
      .flatMap { json =>
        def text(key: String): Option[String] =
          Option(json.get(key)).filter(_.isJsonPrimitive).map(_.getAsString.trim)
        def number(key: String): Option[Long] = Option(json.get(key)).filter(value =>
          value.isJsonPrimitive && value.getAsJsonPrimitive.isNumber
        ).flatMap(value => Try(value.getAsLong).toOption)
        def list(key: String) = Option(json.get(key)).filter(_.isJsonArray).map(_.getAsJsonArray.asScala.toVector.map(
          _.getAsString
        )).getOrElse(Vector.empty)
        val systems = list("systems")
        val executable = list("executable")
        number("format") match
          case Some(found) if found > format  => Left("This package needs a newer aivrelon.")
          case Some(found) if found == format =>
            (
              text("kind"),
              text("id"),
              text("version"),
              text("api").flatMap(ApiVersion.parse),
              number("files"),
              number("size")
            ) match
              case (Some(kind), Some(id), Some(version), Some(api), Some(files), Some(size)) =>
                if !kind.matches("[a-z][a-z-]{0,30}") then Left("The kind of the package is not valid.")
                else if !id.matches(PluginFormat.idPattern) then Left("The id of the package is not valid.")
                else if !version.matches(PluginFormat.versionPattern) then Left("The version is not three numbers.")
                else if systems.exists(!PluginSource.systems.contains(_)) then
                  Left("The package names an unknown system: " + systems.mkString(", "))
                else if files < 0 || size < 0 || files > Int.MaxValue then Left("The size of the package is wrong.")
                else if executable.exists(name =>
                    name.split('/').exists(part => part.isEmpty || part == "." || part == "..")
                  )
                then Left("The package names an unsafe program path.")
                else Right(PackageManifest(kind, id, version, api, systems, files.toInt, size, executable))
              case _ => Left(s"$manifestName needs kind, id, version, api, files and size.")
          case _ => Left(s"$manifestName has no format this aivrelon knows.")
      }

  /** Checks a package and unpacks its files into `target`, which must not exist yet. `sha256`, when given, is the
    * digest the package must have; the archive is checked whole before anything is unpacked. A failed read leaves no
    * `target` behind.
    */
  def read(
    archive: Path,
    sha256: Option[String],
    target: Path,
    limits: PackageLimits = PackageLimits()
  ): Either[String, PackageManifest] =
    var created = false
    val result = Try {
      if !Files.isRegularFile(archive, LinkOption.NOFOLLOW_LINKS) then fail("The package is not a file.")
      if Files.size(archive) > limits.archive then fail(s"The package is larger than ${megabytes(limits.archive)}.")
      sha256.foreach { wanted =>
        val found = Packages.sha256(archive)
        if !found.equalsIgnoreCase(wanted.trim) then
          fail(s"The package is not the published one: its SHA-256 is $found, the catalog says ${wanted.trim}.")
      }
      val entries = centralDirectory(archive)
      entries.foreach(check)
      val folded = entries.map(_.name.stripSuffix("/").toLowerCase(java.util.Locale.ROOT))
      folded.diff(folded.distinct).headOption.foreach(name => fail(s"The package holds \"$name\" twice."))
      if !entries.exists(_.name == manifestName) then fail(s"The package has no $manifestName.")
      Using.resource(ZipFile(archive.toFile, UTF_8)) { zip =>
        val manifest = Option(zip.getEntry(manifestName)).map(entry =>
          Using.resource(zip.getInputStream(entry))(in => String(in.readNBytes(64 * 1024), UTF_8))
        ).toRight(s"The package has no $manifestName.").flatMap(parseManifest).fold(fail, identity)
        val files = entries.filter(entry => entry.name != manifestName && !entry.name.endsWith("/"))
        if files.size != manifest.files then
          fail(s"The package holds ${files.size} files, its $manifestName says ${manifest.files}.")
        if files.size > limits.files then fail(s"The package has more than ${limits.files} files.")
        if manifest.size > limits.bytes then fail(s"The package unpacks to more than ${megabytes(limits.bytes)}.")
        val root = target.toAbsolutePath.normalize
        if Files.exists(root, LinkOption.NOFOLLOW_LINKS) then fail("The folder for the package exists already.")
        Files.createDirectories(root)
        created = true
        var left = manifest.size
        files.foreach { found =>
          val entry = Option(zip.getEntry(found.name)).getOrElse(fail(s"\"${found.name}\" cannot be read."))
          val file = root.resolve(found.name.stripPrefix(folder)).normalize
          if !file.startsWith(root) || file == root then fail(s"The package has an unsafe path: \"${found.name}\".")
          Files.createDirectories(file.getParent)
          left -= Using.resource(zip.getInputStream(entry))(copy(_, file, left, manifest.size))
        }
        if left != 0 then fail(s"The files of the package are smaller than its $manifestName says.")
        val names = files.map(_.name.stripPrefix(folder)).toSet
        manifest.executable.foreach { name =>
          if !names(name) then fail(s"The program \"$name\" is not in the package.")
          executable(root.resolve(name))
        }
        manifest
      }
    }.toEither.left.map {
      case error: PackageError               => error.getMessage
      case error: java.util.zip.ZipException => "The package is damaged: " + error.getMessage
      case _: java.io.EOFException           => "The package is damaged: it ends too early."
      case error                             => "The package cannot be read: " + error.getMessage
    }
    // Only what this read made is removed: a folder that was there before is not touched.
    if result.isLeft && created then PluginRepositories.deleteTree(target)
    result

  /** Lets everyone run the file, as `chmod +x` does. Windows has no such bit. */
  private def executable(file: Path): Unit =
    if Files.getFileStore(file).supportsFileAttributeView("posix") then
      val now = Files.getPosixFilePermissions(file)
      now.addAll(java.util.Set.of(
        attribute.PosixFilePermission.OWNER_EXECUTE,
        attribute.PosixFilePermission.GROUP_EXECUTE,
        attribute.PosixFilePermission.OTHERS_EXECUTE
      ))
      Files.setPosixFilePermissions(file, now)

  /** Whether the file may be run, as the file system says (false on Windows). */
  def isExecutable(file: Path): Boolean =
    Files.getFileStore(file).supportsFileAttributeView("posix") &&
      Files.getPosixFilePermissions(file).contains(attribute.PosixFilePermission.OWNER_EXECUTE)

  private def megabytes(bytes: Long): String = s"${bytes / 1024 / 1024} MB"

  private def fail(message: String): Nothing = throw PackageError(message)

  /** Writes at most `left` bytes and stops at the first byte more. */
  private def copy(from: InputStream, file: Path, left: Long, declared: Long): Long =
    Using.resource(Files.newOutputStream(file, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)) { out =>
      val buffer = new Array[Byte](65536)
      var written = 0L
      var count = from.read(buffer)
      while count >= 0 do
        written += count
        if written > left then fail(s"The files of the package are larger than its $manifestName says ($declared).")
        out.write(buffer, 0, count)
        count = from.read(buffer)
      written
    }

  /** One file as the central directory of the archive lists it. */
  private[forge] case class Listed(name: String, link: Boolean, encrypted: Boolean, special: Boolean = false)

  private def check(entry: Listed): Unit =
    val name = entry.name
    def unsafe = fail(s"The package has an unsafe path: \"${name.take(80)}\".")
    if name.contains('\\') || name.contains(':') || name.contains(0.toChar) || name.startsWith("/") then unsafe
    val parts = name.stripSuffix("/").split("/", -1).toVector
    if parts.exists(part => part.isEmpty || part == "." || part == "..") then unsafe
    if name != manifestName && !name.startsWith(folder) then
      fail(s"\"${name.take(80)}\" is outside \"$folder\" of the package.")
    if entry.link then fail(s"\"${name.take(80)}\" is a link. A package holds only plain files.")
    if entry.encrypted then fail(s"\"${name.take(80)}\" is encrypted.")
    if entry.special then
      fail(s"\"${name.take(80)}\" is a special file (a device or a pipe). A package holds only plain files.")

  /** Reads the central directory itself: only there does an archive say that an entry is a link. */
  private[forge] def centralDirectory(archive: Path): Vector[Listed] =
    Using.resource(RandomAccessFile(archive.toFile, "r")) { file =>
      val length = file.length
      if length < 22 then fail("This is not a package.")
      val tail = new Array[Byte](math.min(length, 22L + 65535).toInt)
      file.seek(length - tail.length)
      file.readFully(tail)
      def short(bytes: Array[Byte], at: Int): Int = (bytes(at) & 0xff) | (bytes(at + 1) & 0xff) << 8
      def int(bytes: Array[Byte], at: Int): Long = short(bytes, at).toLong | short(bytes, at + 2).toLong << 16
      val end = (tail.length - 22 to 0 by -1).find(at => int(tail, at) == 0x06054b50L)
        .getOrElse(fail("This is not a package."))
      val count = short(tail, end + 10)
      val size = int(tail, end + 12)
      val offset = int(tail, end + 16)
      if count == 0xffff || size == 0xffffffffL || offset == 0xffffffffL then fail("The package is too large to read.")
      if offset + size > length then fail("The package is damaged: it ends too early.")
      val directory = new Array[Byte](size.toInt)
      file.seek(offset)
      file.readFully(directory)
      var at = 0
      (0 until count).toVector.map { _ =>
        if at + 46 > directory.length || int(directory, at) != 0x02014b50L then fail("The package is damaged.")
        val system = (directory(at + 5) & 0xff)
        val flags = short(directory, at + 8)
        val nameLength = short(directory, at + 28)
        val extra = short(directory, at + 30)
        val comment = short(directory, at + 32)
        val external = int(directory, at + 38)
        if at + 46 + nameLength > directory.length then fail("The package is damaged.")
        val name = String(directory, at + 46, nameLength, UTF_8)
        at += 46 + nameLength + extra + comment
        // Unix (3) and macOS (19) keep the kind of the file in the upper half: 0xA000 is a symbolic link, 0x8000 a
        // file, 0x4000 a folder; anything else (devices, pipes, sockets) is special.
        val kind = ((external >>> 16) & 0xf000).toInt
        val unix = (system == 3 || system == 19) && kind != 0
        Listed(
          name,
          unix && kind == 0xa000,
          (flags & 1) != 0,
          unix && kind != 0x8000 && kind != 0x4000 && kind != 0xa000
        )
      }
    }

/** A package that cannot be used. The message is for the user. */
final class PackageError(message: String) extends Exception(message)
