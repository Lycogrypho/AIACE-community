package it.grypho.scala.aiace
package simulation

import contract.*
import runtime.Clock

import java.util.concurrent.ConcurrentLinkedQueue
import scala.util.control.NonFatal
import scala.util.{Failure, Success, Try}

/** How fast a run goes in wall-clock time; independent of `Ts`, the plant time per cycle (AIACE Q3). */
enum Speed:
  /** `cycles` per wall-clock second. */
  case PerSecond(cycles: Double)
  /** As fast as the cycles compute (Learn, autotuning). */
  case Unthrottled
  /** No cycle runs but a single step asked for. */
  case Paused

/** The schedule of a paced run (AIACE Q3): a cycle that finishes after its successor's deadline is an overrun,
 *  and the schedule re-bases on the late finish - the run goes late, never skips a cycle (which would
 *  change the control problem) and never bursts to catch up (which would change the wall-clock relation).
 */
object Pacing:

  /** When the next cycle is due, and whether the last one overran.
   *
   *  @param deadline in clock nanoseconds
   *  @param overrun  whether the cycle just run finished after this deadline would have been
   */
  final case class Next(deadline: Long, overrun: Boolean)

  /** The next deadline.
   *
   *  @param deadline when the cycle just run was due
   *  @param finished when it finished
   *  @param speed    the run's speed
   */
  def next(deadline: Long, finished: Long, speed: Speed): Next = speed match
    case Speed.PerSecond(r) =>
      val due = deadline + (1e9 / r).toLong
      if finished > due then Next(finished, overrun = true) else Next(due, overrun = false)
    case Speed.Unthrottled | Speed.Paused => Next(finished, overrun = false)

/** Drives a [[Simulation]] in wall-clock time on one daemon thread (AIACE Q3, AIACE Q24): applies the queued commands
 *  between cycles, runs the cycles at the asked speed, counts overruns, and reports cycles, events and
 *  failures to its listener. A refused step pauses the run. Once stopped it reports nothing more, even from a cycle
 *  that outlasts the stop's wait (AIACE F_0126); the wait for a cycle's deadline is sliced, so a pause, a speed change or
 *  a command takes effect within a slice however slow the speed (AIACE F_0132).
 *
 *  @param initial  the simulation to start from
 *  @param clock    the clock
 *  @param listener who is told what happens
 *  @param stopWait how long `stop` waits for the thread, in milliseconds
 */
final class Runner(initial: Simulation, clock: Clock, listener: Runner.Listener, stopWait: Long = 5000L):

  /** The speed; a change takes effect from the next cycle. */
  @volatile var speed: Speed = Speed.Paused

  @volatile private var state    = initial
  @volatile private var overrun  = 0L
  @volatile private var running  = false
  private var deadline           = clock.nanos()
  private val queue              = ConcurrentLinkedQueue[(Command, EventSource)]()
  private val lock               = Object()
  private var thread: Option[Thread] = None
  @volatile private var retired  = false
  // Held around each report and by `stop`: once `stop` has passed it, no report is under way and none will start.
  private val gate               = Object()
  @volatile private var playing: Option[Scenario] = None
  private var playedUpTo                       = -1L
  // The run's cycle the scenario's cycle 0 falls on: a scenario counts from where it starts (AIACE F_0067).
  private var playedFrom                       = 0L

  /** The simulation as of the last cycle or command. */
  def current: Simulation = state

  /** How many cycles took longer than the period. */
  def overruns: Long = overrun

  /** Queues a command for the next pause between cycles.
   *
   *  @param command what to do
   *  @param source  who does it
   */
  def submit(command: Command, source: EventSource): Unit = queue.add(command -> source)

  /** Tells the listener, unless the runner is stopped (AIACE F_0126). */
  private def tell(report: Runner.Listener => Unit): Unit = gate.synchronized(if !retired then report(listener))

  /** Plays a scenario from the next cycle: its events are applied before their cycles, with the scenario as
   *  source; its `stop` pauses the run and ends it. Live commands stay possible meanwhile (AIACE Q21).
   *
   *  @param scenario the scenario
   */
  def load(scenario: Scenario): Unit = lock.synchronized {
    playing.foreach(old => tell(_.event(Event.of(EventSource.Scenario, EventKind.ScenarioEnded,
      s"${old.name} replaced by ${scenario.name} at cycle ${state.cycle}", ujson.Obj("name" -> old.name)))))
    playing = Some(scenario)
    playedUpTo = state.cycle - 1
    playedFrom = state.cycle
    val stops = scenario.stopAt.fold("")(s => s", stops at cycle ${state.cycle + s}")
    tell(_.event(Event.of(EventSource.Scenario, EventKind.Scenario, s"${scenario.name} playing from cycle ${state.cycle}$stops",
                       ujson.Obj("name" -> scenario.name, "from" -> state.cycle.toDouble))))
  }

  /** Applies the queued commands and runs one cycle now, whatever the speed (single step). */
  def stepOnce(): Unit = lock.synchronized {
    drain()
    cycleOnce()
  }

  /** One turn of the loop: wait for the deadline, run a cycle, schedule the next. */
  private[simulation] def iterate(): Unit = speed match
    case Speed.Paused =>
      lock.synchronized(drain())
      clock.sleepUntil(clock.nanos() + 10_000_000L)
    case s =>
      if awaitDeadline(s) then
        val started = clock.nanos()
        lock.synchronized {
          drain()
          cycleOnce()
        }
        val next = Pacing.next(math.max(deadline, started), clock.nanos(), s)
        if next.overrun then overrun += 1
        deadline = next.deadline

  /** Waits for the deadline in slices of at most [[Runner.Slice]], applying the commands queued meanwhile (AIACE F_0132).
   *
   *  @param s the speed the deadline was set at
   *  @return whether the deadline came at that speed; if the speed changed, the schedule restarts from now
   */
  private def awaitDeadline(s: Speed): Boolean =
    while !retired && speed == s && clock.nanos() < deadline do
      lock.synchronized(drain())
      clock.sleepUntil(math.min(deadline, clock.nanos() + Runner.Slice))
    val same = speed == s
    if !same then deadline = clock.nanos()
    same

  private def drain(): Unit =
    Iterator.continually(Option(queue.poll())).takeWhile(_.isDefined).flatten.foreach { (c, source) =>
      state.command(c, source) match
        case Right((next, event)) =>
          state = next
          tell(_.event(event))
        case Left(failure) =>
          tell(_.event(Simulation.refused(c, failure, source)))
    }

  /** The loaded scenario's events for the coming cycle, once; whether it stops here. */
  private def playScenario(): Boolean =
    playing.filter(_ => state.cycle > playedUpTo) match
      case None => false
      case Some(scenario) =>
        playedUpTo = state.cycle
        val at = state.cycle - playedFrom
        scenario.due(at).foreach { c =>
          state.command(c, EventSource.Scenario) match
            case Right((next, event)) =>
              state = next
              tell(_.event(event))
            case Left(failure) => tell(_.event(Simulation.refused(c, failure, EventSource.Scenario)))
        }
        val stop = scenario.stopAt.contains(at)
        if stop then
          playing = None
          speed = Speed.Paused
          tell(_.event(Event.of(EventSource.Scenario, EventKind.ScenarioEnded,
            s"${scenario.name} ended at cycle ${state.cycle}: the run is paused", ujson.Obj("name" -> scenario.name))))
        stop

  private def cycleOnce(): Unit =
    if !playScenario() then step()

  private def step(): Unit =
    Try(state.step) match
      case Success(Right((next, cycle))) =>
        state = next
        // The listener's failure is reported as such, never left to the loop's last handler (AIACE F_0094).
        Try(tell(_.cycle(cycle))).failed.foreach(e => halt(s"cycle ${cycle.cycle}: the run's listener failed - $e"))
      case Success(Left(failure)) => halt(failure.toString)
      // A throwable is a bug, not a refusal; without this the loop's thread died and the run looked alive (AIACE F_0051).
      case Failure(e) => halt(s"cycle ${state.cycle}: an internal error stopped the run - $e")

  /** Pauses the run and reports why. */
  private def halt(why: String): Unit =
    speed = Speed.Paused
    tell(_.failure(why))

  /** Starts the loop's thread; does nothing if it runs already. */
  def start(): Unit = lock.synchronized {
    if !running then
      running = true
      retired = false
      deadline = clock.nanos()
      // The cycle itself is guarded in `step`; this keeps the thread alive through anything else a turn may throw.
      def loop(): Unit =
        while running do
          try iterate()
          catch
            case _: InterruptedException => ()   // `stop` woke the thread: the loop's condition ends it
            case NonFatal(e)             => halt(s"the run's loop: $e")
            // Out of memory, say: the cycle is lost, the state it started from intact - the run pauses and says so,
            // rather than its thread dying with the run shown running (AIACE F_0131).
            case e: VirtualMachineError  => halt(s"the run's loop: $e")
      val t = Thread(() => loop(), "aiace-simulation")
      t.setDaemon(true)
      t.start()
      thread = Some(t)
  }

  /** Stops the loop's thread: from its return nothing more is reported (AIACE F_0126); the thread is woken from a sleep and
   *  waited for, at most `stopWait` - a cycle still computing then ends unreported. */
  def stop(): Unit =
    gate.synchronized { retired = true }
    running = false
    thread.foreach { t =>
      t.interrupt()
      t.join(stopWait)
    }
    thread = None

/** The runner's listener. */
object Runner:

  /** The longest a paced runner sleeps at once, in clock nanoseconds (AIACE F_0132). */
  val Slice: Long = 50_000_000L

  /** What a runner reports, on its own thread.
   *
   *  @param cycle   each cycle run
   *  @param event   each command applied or refused
   *  @param failure a refused step, after which the run is paused
   */
  final case class Listener(cycle: Cycle => Unit, event: Event => Unit, failure: String => Unit)

  /** Listeners. */
  object Listener:
    /** Reports nothing. */
    val silent: Listener = Listener(_ => (), _ => (), _ => ())
