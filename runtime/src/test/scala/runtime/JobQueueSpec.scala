package it.grypho.scala.aiace
package runtime

import org.scalatest.flatspec.AnyFlatSpec

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{CountDownLatch, TimeUnit}

/** The job queue (AIACE F_0161, AIACE decision E3): a fit never waits behind autotuning, autotuning runs one at a time. */
class JobQueueSpec extends AnyFlatSpec:

  "JobQueue" should "run a shared task while an exclusive one is busy" in {
    val queue   = JobQueue(2)
    val release = CountDownLatch(1)
    val fitted  = CountDownLatch(1)
    try
      // `stop` may interrupt it before it sees the release: an interrupted wait is the task's to end quietly.
      queue.submit(Lane.Exclusive, () => try release.await(5, TimeUnit.SECONDS) catch case _: InterruptedException => false)(_ => ())
      queue.submit(Lane.Shared, () => 42)(v => if v == 42 then fitted.countDown())
      assert(fitted.await(5, TimeUnit.SECONDS))
    finally
      release.countDown()
      queue.stop()
      ()
  }

  it should "run the exclusive lane one task at a time" in {
    val queue   = JobQueue(2)
    val running = AtomicInteger(0)
    val most    = AtomicInteger(0)
    val done    = CountDownLatch(4)
    try
      (1 to 4).foreach { _ =>
        queue.submit(Lane.Exclusive, () =>
          most.accumulateAndGet(running.incrementAndGet(), math.max)
          Thread.sleep(20)
          running.decrementAndGet())(_ => done.countDown())
      }
      assert(done.await(5, TimeUnit.SECONDS))
      assert(most.get == 1)
    finally
      queue.stop()
      ()
  }

  it should "leave a core to the cycles, and have a worker on one core" in {
    assert(JobQueue.workers(8) == 7 && JobQueue.workers(1) == 1)
  }
