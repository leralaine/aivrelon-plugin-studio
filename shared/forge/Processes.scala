package forge

import java.nio.file.Path
import scala.jdk.CollectionConverters.*

/** The one way aivrelon starts another program: every start begins with `builder`, so a rule for all of them is written
  * once, here. The command is always a list of words and never one line for a shell, so nothing in a file name or an
  * answer of an AI can become a command. How a program is read stays with its caller: `CliRunner` keeps a bounded copy
  * of the output with a timeout and a cancel, the debuggers and the terminal keep their own streams. `end` stops a
  * program together with everything it started.
  */
object Processes:
  def builder(command: String*): ProcessBuilder =
    require(command.nonEmpty && command.head.nonEmpty, "No program to start")
    ProcessBuilder(command.asJava)

  def builder(command: Seq[String], folder: Path): ProcessBuilder = builder(command*).directory(folder.toFile)

  /** Asks the program and what it started to end, and forces those still there after `patience` milliseconds. A child
    * left behind would keep the pipes of its parent open.
    */
  def end(process: Process, patience: Long = 250): Unit =
    val all = process.descendants().iterator.asScala.toVector :+ process.toHandle
    all.foreach(_.destroy())
    if patience <= 0 then all.foreach(_.destroyForcibly())
    else if all.exists(_.isAlive) then
      // This thread keeps aivrelon alive: a program that does not listen would stay when aivrelon ends first.
      Threads.lasting(
        "end-programs",
        () =>
          val ended = java.util.concurrent.CompletableFuture.allOf(all.map(_.onExit())*)
          if scala.util.Try(ended.get(patience, java.util.concurrent.TimeUnit.MILLISECONDS)).isFailure then
            all.filter(_.isAlive).foreach(_.destroyForcibly())
      )
