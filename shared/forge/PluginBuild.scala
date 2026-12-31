package forge

import java.net.{URL, URLClassLoader}
import java.nio.file.*
import java.util.jar.{JarEntry, JarOutputStream}
import javax.tools.{Diagnostic, DiagnosticCollector, JavaFileObject, ToolProvider}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** Turns the Java sources of a plugin with full access into its jar, so the author needs nothing but aivrelon. Plugins
  * in Scala or Kotlin bring a finished jar and have no Java files in `src`.
  */
object PluginBuild:
  private def tree(dir: Path): Vector[Path] =
    if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) then Vector.empty
    else
      Using.resource(Files.walk(dir))(_.iterator().asScala.filter(Files.isRegularFile(
        _,
        LinkOption.NOFOLLOW_LINKS
      )).toVector.sorted)

  /** Everything that a build takes from `src`, for whoever makes a package of it. What aivrelon does not install is not
    * built either, or the check would pass with files that the installed plugin does not have.
    */
  def inputs(dir: Path): Vector[Path] =
    val src = dir.resolve("src")
    tree(src).filterNot(file => src.relativize(file).iterator.asScala.exists(part => PluginStore.left(part.toString)))
  def sources(dir: Path): Vector[Path] = inputs(dir).filter(_.toString.endsWith(".java"))

  /** Builds the jar whenever there are sources. A jar that lies beside them may be of another version whatever its time
    * says, and the check looks at the sources only.
    */
  def update(dir: Path, jar: String): Either[Vector[PluginProblem], Unit] =
    if sources(dir).isEmpty then Right(())
    else
      PluginManifest.jarPath(jar).toRight(Vector(PluginProblem("jar", PluginManifest.jarRule)))
        .flatMap(path => build(dir, dir.resolve(path)))

  def build(dir: Path, target: Path): Either[Vector[PluginProblem], Unit] =
    Option(ToolProvider.getSystemJavaCompiler) match
      case None => Left(Vector(PluginProblem("", "This copy of aivrelon cannot build plugins. Add the finished jar.")))
      case Some(compiler) =>
        val classes = Files.createTempDirectory("aivrelon-build-")
        try
          val found = DiagnosticCollector[JavaFileObject]()
          val files =
            compiler.getStandardFileManager(found, java.util.Locale.ENGLISH, java.nio.charset.StandardCharsets.UTF_8)
          val fine = Using.resource(files) { manager =>
            // Annotation processors are programs too, and nothing of a plugin may run before the user agreed.
            val options = Vector(
              "-d",
              classes.toString,
              "-classpath",
              System.getProperty("java.class.path"),
              "-proc:none",
              "-nowarn"
            ).asJava
            compiler.getTask(
              null,
              manager,
              found,
              options,
              null,
              manager.getJavaFileObjects(sources(dir)*)
            ).call().booleanValue
          }
          if !fine then
            Left(found.getDiagnostics.asScala.toVector.filter(_.getKind == Diagnostic.Kind.ERROR).take(20).map {
              problem =>
                val file = Option(problem.getSource).flatMap(source =>
                  Try(dir.toAbsolutePath.relativize(Path.of(source.toUri).toAbsolutePath)).toOption
                )
                PluginProblem(
                  file.fold("src")(path => path.toString.replace('\\', '/') + ":" + problem.getLineNumber),
                  problem.getMessage(java.util.Locale.ENGLISH)
                )
            })
          else
            Files.createDirectories(target.getParent)
            Using.resource(JarOutputStream(Files.newOutputStream(target))) { out =>
              val others = inputs(dir).filterNot(_.toString.endsWith(".java")).map(dir.resolve("src") -> _)
              (tree(classes).map(classes -> _) ++ others).foreach { (base, file) =>
                out.putNextEntry(JarEntry(base.relativize(file).toString.replace('\\', '/')))
                Files.copy(file, out)
                out.closeEntry()
              }
            }
            Right(())
        finally
          Using.resource(Files.walk(classes))(_.iterator().asScala.toVector.reverse).foreach(Files.deleteIfExists(_))

/** Loads one plugin. Its own libraries come first, so two plugins may use different versions of the same one. */
final class PluginLoader(id: String, jar: Path, parent: ClassLoader = classOf[PluginLoader].getClassLoader)
    extends URLClassLoader(PluginLoader.prefix + id, Array[URL](jar.toUri.toURL), parent):
  override def loadClass(name: String, resolve: Boolean): Class[?] = getClassLoadingLock(name).synchronized {
    val found = Option(findLoadedClass(name)).getOrElse(
      if PluginLoader.shared.exists(name.startsWith) then parent.loadClass(name)
      else
        try findClass(name)
        catch case _: ClassNotFoundException => parent.loadClass(name)
    )
    if resolve then resolveClass(found)
    found
  }
  override def getResource(name: String): URL = Option(findResource(name)).getOrElse(super.getResource(name))

object PluginLoader:
  val prefix = "plugin:"

  /** Both sides must see the same classes here. */
  private val shared = Vector(
    "java.",
    "javax.",
    "jdk.",
    "sun.",
    "com.sun.",
    "javafx.",
    "aivrelon.plugin.",
    "org.fxmisc.",
    "org.reactfx.",
    "scala."
  )

  def create(loader: PluginLoader, name: String): aivrelon.plugin.Plugin =
    entry(loader, name).fold(reason => throw IllegalStateException(reason), _.getDeclaredConstructor().newInstance())

  /** The class to start, without running any of its code. */
  def entry(loader: PluginLoader, name: String): Either[String, Class[? <: aivrelon.plugin.Plugin]] =
    Try(Class.forName(name, false, loader)).toEither.left.map(_ => s"The jar has no class \"$name\".").flatMap {
      found =>
        if !classOf[aivrelon.plugin.Plugin].isAssignableFrom(found) then
          Left(s"\"$name\" does not implement aivrelon.plugin.Plugin.")
        else if !java.lang.reflect.Modifier.isPublic(found.getModifiers) ||
          java.lang.reflect.Modifier.isAbstract(found.getModifiers) ||
          !found.getConstructors.exists(_.getParameterCount == 0)
        then Left(s"\"$name\" must be a public class with a public constructor without parameters.")
        else Right(found.asSubclass(classOf[aivrelon.plugin.Plugin]))
    }
