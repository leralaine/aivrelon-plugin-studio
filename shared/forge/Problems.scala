package forge

/** One rule for errors. What the person asked for and did not get is shown to them, in the words of `text`. What the
  * program can go on without is written down with `note`, so that it can be found later. Nothing is swallowed without a
  * reason.
  */
object Problems:
  /** Where notes go. The window puts them into its log. */
  @volatile var report: String => Unit = line => System.err.println(line)
  private val noted = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()

  def text(error: Throwable): String = Option(error.getMessage).getOrElse(error.toString)

  def note(where: String, error: Throwable): Unit = report(where + ": " + text(error))

  /** For what repeats, such as a check on a timer: it is written down the first time only. */
  def noteOnce(where: String, error: Throwable): Unit = if noted.add(where) then note(where, error)

  /** Work that may fail without harm, such as removing a temporary file or closing what has already ended. `why` says
    * why nothing has to happen then; a failure is still written down, once for each reason.
    */
  def ignore(why: String)(work: => Any): Unit = scala.util.Try(work).failed.foreach(noteOnce(why, _))
