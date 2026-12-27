package forge

import scala.concurrent.duration.FiniteDuration

/** Waiting for what tells nothing by itself, such as a port that opens: with a limit and a way to give up. */
object Waiting:
  /** Asks again after `pause` milliseconds. False when the limit passed or it was given up first. */
  def until(limit: FiniteDuration, pause: Long, givenUp: => Boolean = false)(done: => Boolean): Boolean =
    val end = System.nanoTime() + limit.toNanos
    var reached = done
    while !reached && !givenUp && System.nanoTime() < end do
      Thread.sleep(pause)
      reached = done
    reached
