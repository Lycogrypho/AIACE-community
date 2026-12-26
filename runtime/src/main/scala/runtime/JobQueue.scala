package it.grypho.scala.aiace
package runtime

import java.util.concurrent.{ExecutorService, TimeUnit}

/** The lanes of a [[JobQueue]]. */
enum Lane:
  /** Short work (identifications, fits): run first, by several workers. */
  case Shared
  /** Long work (autotuning): one at a time, never ahead of the shared lane's. */
  case Exclusive
/** One queue of heavy work per application (AIACE F_0161, AIACE decision E3): the controllers' jobs run here, off their cycles.
 *  The shared lane has its own workers, so a minutes-long exclusive task never delays a fit; the exclusive lane runs
 *  one task at a time. Every thread is a daemon. Generic - the JDK alone, a task is a function.
 *
 *  @param workers the shared lane's threads
 */
final class JobQueue(workers: Int = JobQueue.workers()):

  private val shared: ExecutorService    = Hardening.pool(math.max(1, workers), "aiace-job")
  private val exclusive: ExecutorService = Hardening.pool(1, "aiace-job-exclusive")

  /** Queues a task; `done` gets its value on the worker that ran it. What the task throws is the caller's to catch.
   *
   *  @param lane the lane
   *  @param work the task
   *  @param done what to do with its value
   */
  def submit[A](lane: Lane, work: () => A)(done: A => Unit): Unit =
    (if lane == Lane.Shared then shared else exclusive).execute(() => done(work()))

  /** Stops taking tasks and interrupts the running ones, then waits for them.
   *
   *  @param millis how long to wait
   *  @return whether every worker stopped in time
   */
  def stop(millis: Long = 1000): Boolean =
    Vector(shared, exclusive).foreach(_.shutdownNow())
    Vector(shared, exclusive).forall(_.awaitTermination(millis, TimeUnit.MILLISECONDS))


/** The queue's sizing. */
object JobQueue:

  /** The shared lane's workers: one core fewer than the machine's, at least one - the cycles keep theirs.
   *
   *  @param cores the machine's cores
   */
  def workers(cores: Int = Runtime.getRuntime.availableProcessors): Int = math.max(1, cores - 1)
