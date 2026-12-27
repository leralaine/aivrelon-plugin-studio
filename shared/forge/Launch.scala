package forge

import scala.concurrent.duration.*
import java.nio.file.{Files, Path}
import java.net.{Socket, InetSocketAddress}
import java.util.concurrent.{ CompletableFuture, TimeUnit, TimeoutException}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}
import scala.util.control.NonFatal

object EntryPoint:
  private val noise = """(?s)/\*.*?\*/|//[^\n]*|"[^"\\]*+(?:\\.[^"\\]*+)*+"|'[^'\\]*+(?:\\.[^'\\]*+)*+'""".r
  def runnable(f: SourceFile): Boolean =
    val raw = f.code
    val text = noise.replaceAllIn(raw, " ")
    def has(pattern: String) = pattern.r.findFirstIn(text).isDefined
    f.language match
      case Language.Text | Language.Html | Language.Css | Language.Json => false
      // Node.js runs these. Code for a browser and tags need the project's own scripts.
      case Language.JavaScript | Language.TypeScript => !Set("jsx", "tsx")(f.name.split('.').last) && raw.trim.nonEmpty && !f.name.endsWith(".d.ts") &&
        !has("""\b(?:document|window)\s*\.""") && !(f.name.endsWith(".js") && has("""<[A-Za-z][^>]*/>|</[A-Za-z]"""))
      case Language.CSharp => has("""\bstatic\s+(?:async\s+)?(?:void|int|Task(?:\s*<\s*int\s*>)?)\s+Main\s*\(""") ||
        // Without Main the statements themselves are the program. They come before every type.
        CSharp.mask(raw).linesIterator.map(_.trim).filterNot(line => line.isEmpty || line.startsWith("#") || line.startsWith("[") || CSharp.isUsing(line)).nextOption()
          .exists(line => !line.matches("(namespace|public|internal|private|protected|abstract|sealed|static|partial|file|readonly|class|struct|interface|enum|record|delegate|extern|unsafe|ref)\\b.*|[{}].*"))
      case Language.Java => has("""\bvoid\s+main\s*\(\s*(?:(?:final\s+)?(?:java\.lang\.)?String\s*(?:\[\s*\]|\.\.\.)\s*\w+)?\s*\)\s*(?:throws\s+[\w., ]+)?\s*\{""")
      case Language.Kotlin => has("""\bfun\s+main\s*\(\s*(?:\w+\s*:\s*Array\s*<\s*String\s*>)?\s*\)\s*(?::\s*Unit\s*)?[={]""")
      case Language.Scala => has("""@main\b""") || has("""\bdef\s+main\s*\(\s*\w+\s*:\s*Array\s*\[\s*String\s*\]""") || has("""\bobject\s+\w+\s+extends\s+App\b""")
      case Language.Go => has("""(?m)^\s*package\s+main\b""") && has("""\bfunc\s+main\s*\(\s*\)\s*\{""")
      case Language.Cpp => has("""\b(?:int|auto|signed)\s+main\s*\([^)]*\)\s*(?:->\s*int\s*)?\{""")
      case Language.Rust => has("""\bfn\s+main\s*\(\s*\)""")
      case Language.Swift => has("""@main\b""") || (Path.of(f.name).getFileName.toString == "main.swift" && has("""(?m)^(?:try\b|await\b|(?:let|var)\s+|\w+(?:\.\w+)*\s*\()"""))
      case Language.Python =>
        """(?m)^if\s+__name__\s*==\s*['"]__main__['"]\s*:""".r.findFirstIn(raw.replaceAll("(?s)\"\"\".*?\"\"\"|'''.*?'''", "")).isDefined

  def commands(f: SourceFile): List[Seq[String]] =
    val n = Path.of(f.name).getFileName.toString
    val run = Seq(if PlatformTools.windows then "./program.exe" else "./program")
    f.language match
      case Language.JavaScript | Language.TypeScript => List(Seq("node", n))
      case Language.Text | Language.Html | Language.Css | Language.Json => throw IllegalArgumentException("No standalone runner")
      case Language.CSharp => List(Seq("dotnet", "run", n))
      case Language.Swift => List(Seq("swiftc") ++ (if f.code.contains("@main") then Seq("-parse-as-library") else Nil) ++ Seq(n,"-o",run.head.stripPrefix("./")), run)
      case Language.Cpp => List(Seq("c++","-std=c++17",n,"-o",run.head.stripPrefix("./")), run)
      case Language.Java =>
        val src = noise.replaceAllIn(f.code," ")
        val pkg = """(?m)^\s*package\s+([\w.]+)\s*;""".r.findFirstMatchIn(src).map(_.group(1) + ".").getOrElse("")
        val cls = """\b(?:class|record|enum|interface)\s+(\w+)""".r.findFirstMatchIn(src).map(_.group(1)).getOrElse(n.stripSuffix(".java"))
        List(Seq("javac","-d",".",n),Seq("java","-Dstdout.encoding=UTF-8","-Dstderr.encoding=UTF-8","-cp",".",pkg + cls))
      case Language.Kotlin => List(KotlinHome.compile(Seq(n,"-include-runtime","-d","program.jar")), Seq("java","-Dstdout.encoding=UTF-8","-Dstderr.encoding=UTF-8","-jar","program.jar"))
      // The Java on this computer runs the program; without --jvm system Scala CLI downloads its own JDK first.
      case Language.Scala => List(Seq(ScalaHome.name, "run", n, "--server=false", "--jvm", "system"))
      case Language.Go => List(Seq("go","build","-o",run.head.stripPrefix("./"),n), run)
      case Language.Rust => List(Seq("rustc",n,"-o",run.head.stripPrefix("./")), run)
      case Language.Python => List(Seq(PythonHome.name,"-u",n))

/** Scala CLI is installed as `scala-cli` or, with Scala 3.5 and later, as `scala`. */
object ScalaHome:
  def name: String = if PlatformTools.program("scala-cli").nonEmpty || PlatformTools.program("scala").isEmpty then "scala-cli" else "scala"

/** Python of a project lives in its folder `.venv`. */
object PythonHome:
  /** Python for Windows is called python, elsewhere python3. */
  val name: String = if PlatformTools.windows then "python" else "python3"
  def inside(folder: Path): Path = if PlatformTools.windows then folder.resolve(".venv").resolve("Scripts").resolve("python.exe") else folder.resolve(".venv").resolve("bin").resolve("python")
  def of(folder: Path): String = Some(inside(folder)).filter(Files.isExecutable(_)).fold(name)(_.toString)

/** How a JVM program of many files starts when no build tool says it. */
object JvmMain:
  private def clean(code: String): String = code.replaceAll("(?s)/\\*.*?\\*/|\"\"\".*?\"\"\"|\"(?:\\\\.|[^\"\\\\\\n])*+\"|//[^\\n]*", " ")

  /** The class that holds `main`, with its package. */
  def name(file: SourceFile): String =
    val code = clean(file.code)
    val pkg = """(?m)^\s*package\s+([\w.]+)""".r.findFirstMatchIn(code).map(_.group(1) + ".").getOrElse("")
    val base = file.name.split('/').last.replaceFirst("\\.\\w+$", "")
    def first(pattern: String) = pattern.r.findFirstMatchIn(code).map(_.group(1))
    pkg + (file.language match
      case Language.Kotlin => base.capitalize + "Kt"
      case Language.Scala => first("""@main\s+def\s+(\w+)""").orElse(first("""\bobject\s+(\w+)""")).getOrElse(base)
      case _ => first("""\bpublic\s+(?:final\s+)?(?:class|record|enum|interface)\s+(\w+)""").orElse(first("""\b(?:class|record|enum|interface)\s+(\w+)""")).getOrElse(base))

/** A program that belongs to a project runs where it lies, with its neighbours, data and packages. */
object InPlace:
  private def above(folder: Path, root: Path, files: String*): Option[Path] =
    Iterator.iterate(folder)(_.getParent).takeWhile(at => at != null && at.startsWith(root)).find(at => files.exists(name => Files.isRegularFile(at.resolve(name))))
  /** The folder and the commands. */
  def of(file: SourceFile, path: Path, root: Path, files: Vector[(SourceFile, Path)] = Vector.empty): Option[(Path, Vector[Vector[String]])] =
    known(file, path, root).orElse(together(file, path, root, files))

  private def known(file: SourceFile, path: Path, root: Path): Option[(Path, Vector[Vector[String]])] = file.language match
    case Language.Python =>
      val home = Iterator.iterate(path.getParent)(_.getParent).takeWhile(at => at != null && at.startsWith(root)).find(at => Files.isDirectory(at.resolve(".venv"))).getOrElse(root)
      Some(home -> Vector(Vector(PythonHome.of(home), "-u", home.relativize(path).toString)))
    // A build of sbt knows the whole project. Without it, Scala CLI takes the folder as it is.
    case Language.Scala if above(path.getParent, root, "build.sbt").nonEmpty => above(path.getParent, root, "build.sbt").map(_ -> Vector(Vector("sbt", "run")))
    case Language.Scala => above(path.getParent, root, "project.scala").map(_ -> Vector(Vector(ScalaHome.name, "run", ".", "--server=false", "--jvm", "system")))
    case Language.Go => above(path.getParent, root, "go.mod").map(_ => path.getParent -> Vector(Vector("go", "run", ".")))
    case Language.Rust => above(path.getParent, root, "Cargo.toml").filter(_.resolve("src/main.rs") == path).map(_ -> Vector(Vector("cargo", "run")))
    case Language.Swift => above(path.getParent, root, "Package.swift").map(_ -> Vector(Vector("swift", "run")))
    case Language.Java | Language.Kotlin =>
      above(path.getParent, root, "build.gradle.kts", "build.gradle").filter(at => Vector("build.gradle.kts", "build.gradle").map(at.resolve).filter(Files.isRegularFile(_)).exists(script =>
        Try(Files.readString(script)).toOption.exists(text => "\\bapplication\\b".r.findFirstIn(text).nonEmpty && "mainClass".r.findFirstIn(text).nonEmpty))).map { at =>
        val wrapper = above(at, root, if PlatformTools.windows then "gradlew.bat" else "gradlew").map(_.resolve(if PlatformTools.windows then "gradlew.bat" else "gradlew").toString)
        // The wrapper of a downloaded project may have lost its right to run.
        at -> Vector(wrapper.fold(Vector("gradle"))(script => if PlatformTools.windows then Vector(script) else Vector("sh", script)) ++ Vector("--console=plain", "run"))
      }.orElse(above(path.getParent, root, "pom.xml").map(at => at -> Vector(Vector("mvn", "-q", "compile", "exec:java", "-Dexec.mainClass=" + JvmMain.name(file)))))
    case _ => None

  /** A program of several files without a build tool: everything of its language is compiled together. */
  private def together(file: SourceFile, path: Path, root: Path, files: Vector[(SourceFile, Path)]): Option[(Path, Vector[Vector[String]])] =
    val same = files.filter((other, at) => other.language == file.language && at.startsWith(root))
    // The other programs of C++ have a main of their own.
    val needed = if file.language == Language.Cpp then same.filter((other, at) => at.getParent == path.getParent && (at == path || !EntryPoint.runnable(other))) else same
    val sources = needed.map((_, at) => root.relativize(at).toString).filterNot(name => name.endsWith(".h") || name.endsWith(".hpp") || name.endsWith(".kts")).sorted
    def built = Files.createTempDirectory("aivrelon-build-")
    Option.when(sources.size > 1)(file.language).collect {
      case Language.Java =>
        val out = built
        Vector(Vector("javac", "-d", out.toString) ++ sources, Vector("java", "-Dstdout.encoding=UTF-8","-Dstderr.encoding=UTF-8","-cp", out.toString, JvmMain.name(file)))
      case Language.Kotlin =>
        val jar = built.resolve("program.jar").toString
        Vector(KotlinHome.compile(sources ++ Vector("-include-runtime", "-d", jar)), Vector("java", "-Dstdout.encoding=UTF-8","-Dstderr.encoding=UTF-8","-cp", jar, JvmMain.name(file)))
      case Language.Scala => Vector(Vector(ScalaHome.name, "run") ++ sources ++ Vector("--main-class", JvmMain.name(file), "--server=false", "--jvm", "system"))
      case Language.Cpp =>
        val program = built.resolve(if PlatformTools.windows then "program.exe" else "program").toString
        Vector(Vector("c++", "-std=c++17") ++ sources ++ Vector("-o", program), Vector(program))
    }.map(root -> _)

enum Gate(val title: String):
  case Started extends Gate("No wait")
  case Output extends Gate("Log contains")
  case Port extends Gate("Local TCP port")
  case Success extends Gate("Exit code 0")
  override def toString = title

case class Service(name: String, directory: String, command: String, gate: Gate = Gate.Started,
                   matchText: String = "", timeout: Int = 60, included: Boolean = true):
  override def toString = name
  def plan: LaunchPlan =
    require(name.nonEmpty, "Enter a service name")
    require(directory.nonEmpty && Path.of(directory).isAbsolute && Files.isDirectory(Path.of(directory)), "Choose a working directory")
    require(timeout >= 1 && timeout <= 86400, "Timeout must be 1–86400 seconds")
    if gate == Gate.Port then require(matchText.toIntOption.exists(p => p > 0 && p <= 65535), "Enter a port from 1 to 65535")
    if gate == Gate.Output then require(matchText.nonEmpty, "Enter a log fragment")
    LaunchPlan(this, List(Service.arguments(command)))

object Service:
  def arguments(line: String): Seq[String] =
    val result = Vector.newBuilder[String]
    val word = StringBuilder()
    var quote = 0.toChar
    var escaped = false
    var active = false
    def finish(): Unit =
      if active then result += word.toString
      word.clear()
      active = false
    line.foreach { c =>
      if escaped then
        word += c
        escaped = false
      else if c == 92 && quote != 39 && !PlatformTools.windows then escaped = true
      else if quote != 0 then
        if c == quote then quote = 0.toChar else word += c
      else if c == 34 || c == 39 then quote = c
      else if c.isWhitespace then finish()
      else word += c
      if !c.isWhitespace || word.nonEmpty then active = true
    }
    require(!escaped && quote == 0, "Close the quote or escape in the command")
    finish()
    val args = result.result()
    require(args.headOption.exists(_.nonEmpty), "Enter a launch command")
    args

case class LaunchPlan(service: Service, commands: List[Seq[String]], temporary: Boolean = false)
object LaunchPlan:
  def file(f: SourceFile): LaunchPlan =
    require(EntryPoint.runnable(f), "No main entry point found")
    val dir = Files.createTempDirectory("aivrelon-run-")
    Files.writeString(dir.resolve(Path.of(f.name).getFileName), f.code)
    LaunchPlan(Service(f.name, dir.toString, "", timeout = 300), EntryPoint.commands(f), true)


final class Supervisor(event: (String, String, String) => Unit):
  private val running = scala.collection.mutable.Map.empty[String, Job]
  private var closed = false
  private val path = PlatformTools.search
  private def executable(name: String): String =
    if name.contains("/") || Path.of(name).isAbsolute || name.contains(java.io.File.separator) then name
    else PlatformTools.program(name).getOrElse(throw IllegalArgumentException(s"$name not found. Install the toolchain or specify its full path."))
  private def open(port: Int): Boolean =
    Try(Using.resource(new Socket())(_.connect(new InetSocketAddress("127.0.0.1", port), 150))).isSuccess

  def active: Set[String] = synchronized(running.keySet.toSet)
  def start(plans: Seq[LaunchPlan]): Unit = synchronized {
    require(!closed && plans.nonEmpty, "Select services to launch")
    val names = plans.map(_.service.name)
    require(names.distinct.size == names.size, "Service names must be unique")
    val busy = names.filter(running.contains)
    require(busy.isEmpty, "Already running or queued: " + busy.mkString(", "))
    val jobs = plans.map(p => new Job(p))
    jobs.foreach { j =>
      running(j.spec.name) = j
      j.report("Queued")
    }
    Thread.ofVirtual().start(() =>
      var proceed = true
      jobs.foreach { j =>
        if !proceed || j.stopped then
          j.finish("Skipped")
          proceed = false
        else proceed = j.launch()
      }
    )
  }
  /** Sends a line of text to a running program's input. False when nothing is running under that name. */
  def send(name: String, text: String): Boolean = synchronized { running.get(name).exists(_.write(text)) }
  def stop(name: String): Unit = synchronized { running.get(name).foreach(_.cancel()) }
  def stopAll(): Unit = synchronized { running.values.toList.foreach(_.cancel()) }
  def close(): Unit = synchronized {
    closed = true
    stopAll()
  }

  private class Job(plan: LaunchPlan):
    val spec = plan.service
    @volatile var stopped = false
    @volatile private var child: Process = null
    /** The program's input. It stays open while the program runs, so typed lines reach it. */
    @volatile private var stdin: java.io.OutputStream = null
    private val ready = CompletableFuture[Boolean]()
    private val dir = Path.of(spec.directory)
    private var done = false
    def report(status: String, text: String = ""): Unit = event(spec.name, status, text)
    /** Writes a line to the program's input. False when the program has no open input. */
    def write(text: String): Boolean =
      val out = stdin
      out != null && Try { out.write((text + "\n").getBytes("UTF-8")); out.flush() }.isSuccess
    def finish(status: String, reason: String = ""): Unit = Supervisor.this.synchronized {
      if !done then
        done = true
        Try(stdin.close())
        running.remove(spec.name)
        report(status, reason)
        ready.complete(false)
        if plan.temporary then Try(Using.resource(Files.walk(dir))(_.iterator.asScala.toList.reverse.foreach(Files.deleteIfExists(_))))
    }
    def cancel(): Unit =
      stopped = true
      ready.complete(false)
      val p = child
      if p != null then
        val tree = p.descendants().iterator.asScala.toList.reverse :+ p.toHandle
        tree.foreach(h => Try(h.destroy()))
        Thread.ofPlatform().start(() =>
          Try(java.util.concurrent.CompletableFuture.allOf(tree.map(_.onExit())*).get(500, TimeUnit.MILLISECONDS))
          tree.filter(_.isAlive).foreach(h => Try(h.destroyForcibly()))
        )
    private def signal(): Unit = Supervisor.this.synchronized {
      if !done && !stopped && !ready.isDone then
        report(if spec.gate == Gate.Started then "Running" else "Ready")
        ready.complete(true)
    }
    private def execute(): Unit =
      try
        var exit = 0
        val it = plan.commands.iterator
        while it.hasNext && exit == 0 && !stopped do
          val args = it.next()
          val cmd = executable(PlatformTools.inside(dir, args.head)) +: args.tail
          val builder = new ProcessBuilder(cmd.asJava).directory(dir.toFile).redirectErrorStream(true)
          PlatformTools.putPath(builder.environment(), path.mkString(java.io.File.pathSeparator))
          // Python writes its prompts at once, so a typed answer follows the question on screen.
          builder.environment().put("PYTHONUNBUFFERED", "1")
          val process = Supervisor.this.synchronized {
            if stopped then throw InterruptedException()
            report(if it.hasNext then "Compiling" else "Starting")
            child = builder.start()
            stdin = child.getOutputStream
            child
          }
          if !it.hasNext && spec.gate == Gate.Started then signal()
          Using.resource(process.inputReader(java.nio.charset.StandardCharsets.UTF_8)) { reader =>
            val pending = StringBuilder()
            def emit(text: String): Unit =
              report("", text)
              if spec.gate == Gate.Output && text.contains(spec.matchText) then signal()
            // A prompt such as "First number: " has no line end, so a line is also shown when no more text is ready.
            var code = reader.read()
            while code != -1 do
              if code == '\n' then
                emit(pending.toString.stripSuffix("\r"))
                pending.clear()
              else pending.append(code.toChar)
              // A line without an end is shown in pieces, so that it does not fill the memory.
              if pending.nonEmpty && (!reader.ready() || pending.length >= Lines.longest) then
                emit(pending.toString)
                pending.clear()
              code = reader.read()
            if pending.nonEmpty then emit(pending.toString)
          }
          exit = process.waitFor()
        if stopped then finish("Stopped")
        else
          if exit == 0 && spec.gate == Gate.Success then signal()
          val missing = !ready.isDone && exit == 0
          finish(if missing then "Not ready" else s"Exit $exit", if missing then "Exited before readiness" else "")
      catch
        case _: InterruptedException => finish("Stopped")
        case NonFatal(e) =>
          if child != null && child.isAlive then cancel()
          finish("Failed", e.getMessage)
    def launch(): Boolean =
      try
        if spec.gate == Gate.Port && open(spec.matchText.toInt) then
          finish("Failed", "Port " + spec.matchText + " is already in use")
          return false
        val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(spec.timeout)
        Supervisor.this.synchronized {
          if closed || stopped then finish("Stopped")
          else Thread.ofVirtual().start(() => execute())
        }
        if spec.gate == Gate.Port then
          Waiting.until((deadline - System.nanoTime()).nanos, 100) {
            val p = child
            if !ready.isDone && p != null && p.isAlive && open(spec.matchText.toInt) then signal()
            ready.isDone
          }
        ready.get(math.max(1L, deadline - System.nanoTime()), TimeUnit.NANOSECONDS)
      catch
        case _: TimeoutException =>
          Supervisor.this.synchronized {
            report("Timeout", "Not ready after " + spec.timeout + "s. Remaining steps skipped.")
            cancel()
          }
          false
        case NonFatal(e) =>
          finish("Failed", e.getMessage)
          false

