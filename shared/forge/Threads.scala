package forge

import java.util.concurrent.{ExecutorService, Executors, ScheduledExecutorService, ThreadFactory}

/** The one way aivrelon works beside the window. Every thread and every pool is made here, with a name that tells in a
  * dump of threads what it is for, and none keeps aivrelon alive when the window is closed: the pools end in `close`.
  *   - `io`: short work that waits, on a virtual thread: a file, a socket, a program, a question to the internet.
  *   - `daemon`: a platform thread for as long as what it serves lives: the reader of a debugger, a watcher of files.
  *   - `single`, `pool`, `scheduled`: work that comes in order, work that shares a few cores, work on a clock.
  *   - `ui`: the way back to the window.
  * `Tasks` (cancellable work over a whole project) and `Jobs` (queued work the person sees) are built on these.
  */
object Threads:
  private val pools = java.util.concurrent.ConcurrentLinkedQueue[ExecutorService]()
  private def named(name: String) = if name.startsWith("aivrelon-") then name else "aivrelon-" + name
  private def kept[A <: ExecutorService](pool: A): A =
    // A pool that its owner already closed, such as the thread of a plugin that stopped, is forgotten.
    pools.removeIf(_.isShutdown)
    pools.add(pool)
    pool

  def io(work: Runnable): Thread = Thread.ofVirtual().name("aivrelon-io").start(work)
  def io(name: String, work: Runnable): Thread = Thread.ofVirtual().name(named(name)).start(work)
  def daemon(name: String, work: Runnable): Thread = unstarted(name, work).tap(_.start())
  def unstarted(name: String, work: Runnable): Thread =
    Thread.ofPlatform().daemon().name(named(name)).unstarted(work)

  /** A platform thread that keeps aivrelon alive until it is done: only for a few moments of work that must finish,
    * such as stopping what a program started.
    */
  def lasting(name: String, work: Runnable): Thread = Thread.ofPlatform().name(named(name)).start(work)

  def threads(name: String, priority: Int = Thread.NORM_PRIORITY): ThreadFactory = work =>
    val thread = Thread.ofPlatform().daemon().name(named(name)).unstarted(work)
    thread.setPriority(priority)
    thread

  def single(name: String): ExecutorService = kept(Executors.newSingleThreadExecutor(threads(name)))
  def pool(name: String, size: Int, priority: Int = Thread.NORM_PRIORITY): ExecutorService =
    kept(Executors.newFixedThreadPool(size, threads(name, priority)))
  def cached(name: String): ExecutorService = kept(Executors.newCachedThreadPool(threads(name)))

  private var shared = Option.empty[ExecutorService]
  private def cores: ExecutorService = synchronized {
    shared.filterNot(_.isShutdown).getOrElse {
      val made = pool("cores", Runtime.getRuntime.availableProcessors.max(1))
      shared = Some(made)
      made
    }
  }

  /** Work for each of `items` side by side on the cores, back when all is done; the first error is thrown again. On a
    * thread of the cores already, or once the pools are closed, the items go one after another, so nothing waits for
    * itself.
    */
  def parallel[A](items: Seq[A])(work: A => Unit): Unit =
    if items.size <= 1 || Thread.currentThread.getName == named("cores") then items.foreach(work)
    else
      val running = scala.util.Try(items.map(item => cores.submit((() => work(item)): Runnable)))
      running match
        case scala.util.Failure(_: java.util.concurrent.RejectedExecutionException) => items.foreach(work)
        case scala.util.Failure(error)                                              => throw error
        case scala.util.Success(futures)                                            =>
          futures.foreach(future =>
            try future.get()
            catch
              case wrapped: java.util.concurrent.ExecutionException => throw Option(wrapped.getCause).getOrElse(wrapped)
          )
  def scheduled(name: String): ScheduledExecutorService =
    kept(Executors.newSingleThreadScheduledExecutor(threads(name)))

  /** Runs on the thread of the window: at once when already there. */
  def ui(work: => Unit): Unit =
    if javafx.application.Platform.isFxApplicationThread then work else javafx.application.Platform.runLater(() => work)

  /** When aivrelon ends: the pools stop taking work and their threads are told to stop. */
  def close(): Unit =
    var pool = pools.poll()
    while pool != null do
      pool.shutdownNow()
      pool = pools.poll()

  extension (thread: Thread) private def tap(start: Thread => Unit): Thread = { start(thread); thread }
