package it.grypho.scala.aiace
package simulation

import contract.*
import org.scalatest.flatspec.AnyFlatSpec
import runtime.Clock

import Fixtures.*

class PacingSpec extends AnyFlatSpec:

  private val ms = 1_000_000L

  "Pacing" should "schedule the next cycle one period after the last deadline" in {
    assert(Pacing.next(0, 20 * ms, Speed.PerSecond(10)) == Pacing.Next(100 * ms, overrun = false))
  }

  it should "count an overrun, and run late from the late finish rather than skip or catch up" in {
    assert(Pacing.next(0, 150 * ms, Speed.PerSecond(10)) == Pacing.Next(150 * ms, overrun = true))
  }

  it should "never wait when unthrottled" in {
    assert(Pacing.next(0, 150 * ms, Speed.Unthrottled) == Pacing.Next(150 * ms, overrun = false))
  }

  "The runner" should "run at its speed on its clock, with no overrun when cycles are quick" in {
    val clock  = FakeClock()
    val runner = Runner(simulation(), clock, Runner.Listener.silent)
    runner.speed = Speed.PerSecond(10)
    (1 to 5).foreach(_ => runner.iterate())
    assert(runner.current.cycle == 5)
    assert(clock.now == 400 * ms)
    assert(runner.overruns == 0)
  }

  it should "count the cycles that took longer than the period" in {
    val clock  = FakeClock(cost = 150 * ms)   // 150 ms between the readings around a cycle: longer than the period
    val runner = Runner(simulation(), clock, Runner.Listener.silent)
    runner.speed = Speed.PerSecond(10)
    (1 to 5).foreach(_ => runner.iterate())
    assert(runner.current.cycle == 5)
    assert(runner.overruns == 5)
  }

  it should "apply submitted commands before the next cycle, and report them and the cycles" in {
    val events = Vector.newBuilder[Event]
    val cycles = Vector.newBuilder[Cycle]
    val runner = Runner(simulation(), FakeClock(), Runner.Listener(cycles += _, events += _, _ => ()))
    runner.submit(Command.EnterPhase("Process"), EventSource.User)
    runner.submit(Command.SetManualMv("FCV2", 120), EventSource.User)   // refused: out of range
    runner.stepOnce()
    assert(runner.current.phase.contains("Process"))
    assert(events.result().map(_.kind) == Vector("phase", "refused"))
    assert(cycles.result().size == 1)
  }

  it should "run a single step while paused, and nothing else" in {
    val runner = Runner(simulation(), FakeClock(), Runner.Listener.silent)
    runner.speed = Speed.Paused
    (1 to 3).foreach(_ => runner.iterate())
    assert(runner.current.cycle == 0)
    runner.stepOnce()
    assert(runner.current.cycle == 1)
  }

  it should "stop on a refused step and report it" in {
    val failures = Vector.newBuilder[String]
    val runner = Runner(simulation(plantModel = RefusingPlant), FakeClock(), Runner.Listener(_ => (), _ => (), failures += _))
    runner.speed = Speed.Unthrottled
    runner.iterate()
    assert(runner.speed == Speed.Paused)
    assert(failures.result().size == 1)
  }

  it should "pause and report a cycle that throws, rather than let its thread die (AIACE F_0051)" in {
    val failures = scala.collection.mutable.ArrayBuffer.empty[String]
    val runner = Runner(simulation(plantModel = ThrowingPlant), FakeClock(), Runner.Listener(_ => (), _ => (), failures += _))
    runner.speed = Speed.PerSecond(10)
    runner.iterate()
    assert(runner.speed == Speed.Paused)
    assert(failures.exists(_.contains("a bug")), failures)
    runner.stepOnce()
    assert(failures.size == 2, "a single step reports it the same way")
  }

  it should "wait for a slow cycle's deadline in slices, so a pause or a command takes effect meanwhile (AIACE F_0132)" in {
    val clock  = FakeClock()
    val runner = Runner(simulation(), clock, Runner.Listener.silent)
    runner.speed = Speed.PerSecond(0.001)   // a cycle every 1000 s
    runner.iterate()
    assert(runner.current.cycle == 1)
    clock.onSleep = () =>
      if clock.sleeps == 2 then runner.submit(Command.EnterPhase("Process"), EventSource.User)
      if clock.sleeps == 3 then runner.speed = Speed.Paused
    runner.iterate()
    val waited = clock.now
    assert(runner.current.cycle == 1, "no cycle ran: the pause came first")
    assert(waited < 1_000 * ms, s"the pause was seen within slices, not after the whole period: $waited ns")
    assert(runner.current.phase.contains("Process"), "a command submitted during the wait was applied in it")
  }

  it should "report nothing after its stop, even from a cycle that outlasts the stop's wait (AIACE F_0126)" in {
    val entered = java.util.concurrent.CountDownLatch(1)
    val release = java.util.concurrent.CountDownLatch(1)
    val cycles  = java.util.concurrent.atomic.AtomicInteger(0)
    val events  = java.util.concurrent.atomic.AtomicInteger(0)
    val runner  = Runner(simulation(plantModel = BlockingPlant(plant(), entered, release)), Clock.system,
                         Runner.Listener(_ => cycles.incrementAndGet(), _ => events.incrementAndGet(), _ => events.incrementAndGet()),
                         stopWait = 50)
    runner.speed = Speed.Unthrottled
    runner.start()
    assert(entered.await(5, java.util.concurrent.TimeUnit.SECONDS))
    runner.stop()                       // gives up waiting after 50 ms: the cycle is still blocked
    val (c, e) = (cycles.get, events.get)
    release.countDown()
    Thread.sleep(200)
    val quiet = cycles.get == c && events.get == e
    assert(quiet, s"the superseded run reported ${cycles.get - c} cycles and ${events.get - e} events after its stop")
  }

  it should "run on its own thread until stopped" in {
    val runner = Runner(simulation(), Clock.system, Runner.Listener.silent)
    runner.speed = Speed.Unthrottled
    runner.start()
    val deadline = System.nanoTime() + 5_000 * ms
    while runner.current.cycle < 20 && System.nanoTime() < deadline do Thread.sleep(5)
    runner.stop()
    val stopped = runner.current.cycle
    assert(stopped >= 20)
    Thread.sleep(50)
    assert(runner.current.cycle == stopped)
  }
