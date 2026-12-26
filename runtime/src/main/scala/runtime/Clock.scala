package it.grypho.scala.aiace
package runtime

/** Wall-clock time, injectable so that pacing is tested without waiting. */
trait Clock:
  /** The time, in nanoseconds from any origin. */
  def nanos(): Long
  /** Returns at `deadline` or later. */
  def sleepUntil(deadline: Long): Unit

/** The clocks. */
object Clock:

  /** The JVM's monotonic clock. */
  val system: Clock = new Clock:
    def nanos(): Long = System.nanoTime()
    def sleepUntil(deadline: Long): Unit =
      val wait = deadline - System.nanoTime()
      if wait > 0 then Thread.sleep(wait / 1_000_000, (wait % 1_000_000).toInt)
