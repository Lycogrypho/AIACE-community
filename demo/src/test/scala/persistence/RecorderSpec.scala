package it.grypho.scala.aiace
package persistence

import contract.*
import org.scalatest.flatspec.AnyFlatSpec
import simulation.{Fixtures, Settings}

import java.nio.file.Files

class RecorderSpec extends AnyFlatSpec:

  private def store() = RunStore.open(Engine.Sqlite, Files.createTempDirectory("aiace-rec").resolve("r.sqlite"))
    .fold(f => fail(f.toString), identity)

  "A recorder" should "write every cycle and event of a run, in batches, off the run's thread" in {
    val s   = store()
    val sim = Fixtures.simulation(Settings(measurementNoise = 0.01, seed = 3))
    // What is written, not how fast: a loaded machine (the full suite) once needed more than the default stop's wait.
    val rec = Recorder(s, batchCycles = 100, flushMillis = 1000, stopWait = 30000)
    val run = rec.start(sim).fold(f => fail(f.toString), identity)
    val (_, cycles) = Fixtures.runCycles(sim, 250)
    cycles.foreach(rec.cycle)
    rec.event(Event(EventSource.User, "mv", "FCV2 = 80", ujson.Null), 10)
    assert(rec.stop().isRight)
    // 3 MVs and 4 PVs per cycle, no setpoint without a controller.
    assert(s.sampleCount(run) == Right(250L * 7))
    assert(s.eventCount(run) == Right(1L))
    s.close()
  }

  /** Whether the recorder's writer waits for `lock`'s monitor. */
  private def writerBlockedOn(lock: AnyRef): Boolean =
    java.lang.management.ManagementFactory.getThreadMXBean.dumpAllThreads(true, false).exists(i =>
      i.getThreadName == "aiace-recorder" && i.getThreadState == Thread.State.BLOCKED &&
        Option(i.getLockInfo).exists(_.getIdentityHashCode == System.identityHashCode(lock)))

  it should "bound its backlog when the database falls behind, and say so (AIACE F_0140, AIACE F_0254)" in {
    val s      = store()
    val sim    = Fixtures.simulation()
    val cycles = Fixtures.runCycles(sim, 60)._2
    val rec    = Recorder(s, batchCycles = 5, flushMillis = 1000, maxBacklog = 20)
    val run    = rec.start(sim).fold(f => fail(f.toString), identity)
    // The store's monitor held: its writes wait, as a slow disk's would, while the run goes on. The slowest writer,
    // whatever the machine (AIACE F_0254: a CI runner was one): it takes its first batch only when the backlog is full -
    // the recorder's own monitor held meanwhile - and the run then fills the backlog again.
    s.synchronized {
      rec.synchronized(cycles.take(20).foreach(rec.cycle))
      val deadline = System.nanoTime() + 10_000_000_000L
      while !writerBlockedOn(s) && System.nanoTime() < deadline do Thread.sleep(5)
      val waiting: Boolean = writerBlockedOn(s)
      assert(waiting)
      cycles.drop(20).foreach(rec.cycle)
    }
    val behind = rec.lastFailure.exists(_.toString.contains("falls behind the run: 20 cycles not recorded"))
    assert(behind, rec.lastFailure)
    rec.stop()
    // The batch being written, itself at most a full backlog, and the backlog: 40 cycles of 3 MVs and 4 PVs.
    assert(s.sampleCount(run) == Right((20L + 20) * 7))
    s.close()
  }

  it should "report a stop whose last writes did not finish in time, never a clean end (AIACE F_0140)" in {
    val s   = store()
    val sim = Fixtures.simulation()
    val rec = Recorder(s, batchCycles = 100, flushMillis = 1000, stopWait = 200)
    rec.start(sim).fold(f => fail(f.toString), identity)
    Fixtures.runCycles(sim, 10)._2.foreach(rec.cycle)
    val stopped = s.synchronized(rec.stop())
    assert(stopped.left.exists(_.toString.contains("did not finish")), stopped)
    s.close()
  }

  it should "wait at its stop for a slow database that goes on writing (F_0046)" in {
    val s = store()
    // Writes of 50 ms each, 70 of them: together past the stop's wait, each a sixtieth of it. They reach no disk: on a
    // loaded machine one SQLite commit took more than a second.
    val events = java.util.concurrent.atomic.AtomicInteger()
    val ended  = java.util.concurrent.atomic.AtomicBoolean()
    val slow   = new RunStore:
      export s.{append as _, event as _, endRun as _, *}
      def append(run: Long, samples: Vector[runtime.SampleRow]): Either[StoreFailure, Unit] = Right(())
      def event(run: Long, cycle: Long, e: Event): Either[StoreFailure, Unit] =
        Thread.sleep(50)
        events.incrementAndGet()
        Right(())
      def endRun(run: Long): Either[StoreFailure, Unit] = Right(ended.set(true))
    val rec = Recorder(slow, flushMillis = 60000, stopWait = 3000)
    rec.start(Fixtures.simulation()).fold(f => fail(f.toString), identity)
    (1 to 70).foreach(i => rec.event(Event(EventSource.User, "mv", "x", ujson.Null), i.toLong))
    val stopped = rec.stop()
    val (written, closed) = (events.get, ended.get)
    assert(stopped == Right(()) && written == 70 && closed, (stopped, written, closed))
    s.close()
  }
  it should "never throw at the run's thread while it is being stopped (AIACE F_0094)" in {
    // The race of AIACE F_0094: the writer shut down while the run still handed it cycles and events. Stopped from the test's
    // thread while another feeds it, repeatedly; any throwable on the feeding thread fails the test.
    val s      = store()
    val sim    = Fixtures.simulation()
    val cycles = Fixtures.runCycles(sim, 20)._2
    val thrown = java.util.concurrent.atomic.AtomicReference[Option[Throwable]](None)
    for _ <- 1 to 10 do
      val rec     = Recorder(s, batchCycles = 5, flushMillis = 1000)
      rec.start(sim).fold(f => fail(f.toString), identity)
      val running = java.util.concurrent.atomic.AtomicBoolean(true)
      // Bounded, and paced by the writer: a tight loop of batches of one filled its queue faster than SQLite writes.
      val feeder  = Thread(() =>
        try
          var n = 0
          while running.get() && n < 400 do
            cycles.foreach(rec.cycle)
            rec.event(Event(EventSource.User, "mv", "x", ujson.Null), 1)
            n += 1
            Thread.`yield`()
        catch case e: Throwable => thrown.set(Some(e)))
      feeder.start()
      Thread.sleep(5)
      rec.stop()
      running.set(false)
      feeder.join(2000)
    val none: Boolean = thrown.get().isEmpty
    assert(none, thrown.get())
    s.close()
  }

  it should "flush on time as well as on count" in {
    val s   = store()
    val sim = Fixtures.simulation()
    val rec = Recorder(s, batchCycles = 1000, flushMillis = 50)
    val run = rec.start(sim).fold(f => fail(f.toString), identity)
    Fixtures.runCycles(sim, 5)._2.foreach(rec.cycle)
    // A 50 ms flush, waited for up to 10 s: a loaded machine (the full suite) once took more than 2 s.
    val deadline = System.nanoTime() + 10_000_000_000L
    while s.sampleCount(run) != Right(35L) && System.nanoTime() < deadline do Thread.sleep(10)
    assert(s.sampleCount(run) == Right(35L))
    rec.stop()
    s.close()
  }
