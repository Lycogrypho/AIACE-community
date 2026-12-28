package it.grypho.scala.aiace
package persistence

import contract.*
import runtime.SampleRow
import simulation.{Cycle, Simulation}

import java.util.concurrent.{Executors, ScheduledExecutorService, TimeUnit}
import scala.collection.mutable.ArrayBuffer
import scala.util.Try

/** Records one run into a [[RunStore]] (AIACE Q22): the cycles and events the run's listener reports are queued
 *  and written on the recorder's own thread, one transaction per `batchCycles` cycles or `flushMillis`,
 *  whichever comes first - the run's thread never waits for the disk. A database slower than the run holds at most
 *  `maxBacklog` cycles queued, besides the batch it is writing - itself up to `maxBacklog` cycles, when the writer
 *  takes it late (AIACE F_0254): so at most twice `maxBacklog` in memory. The cycles beyond are dropped and the failure says
 *  how many (AIACE F_0140).
 *
 *  @param store       where to write
 *  @param batchCycles cycles per transaction, at most
 *  @param flushMillis the longest a cycle waits to be written
 *  @param maxBacklog  the most cycles queued and not yet taken to be written (a batch being written is not queued)
 *  @param stopWait    the longest `stop` waits without a queued write finishing, in milliseconds: a slow database that goes
 *                     on writing is waited for to the end, one that is stuck is not (F_0046)
 */
final class Recorder(store: RunStore, batchCycles: Int = 100, flushMillis: Long = 1000, maxBacklog: Int = 20000,
                     stopWait: Long = 10000):

  private val writer: ScheduledExecutorService = Executors.newSingleThreadScheduledExecutor { r =>
    val t = Thread(r, "aiace-recorder")
    t.setDaemon(true)
    t
  }
  private val pending           = ArrayBuffer.empty[SampleRow]
  private var pendingCycles     = 0
  private var dropped           = 0L
  @volatile private var current = Option.empty[(Long, Vector[(String, String)])]
  @volatile private var failure = Option.empty[StoreFailure]
  // The writer's finished tasks: only its thread changes it, `stop` reads it.
  @volatile private var written = 0L

  /** The run being recorded, if any. */
  def run: Option[Long] = current.map(_._1)

  /** The last write that failed, if any: recording goes on, the UI says so. */
  def lastFailure: Option[StoreFailure] = failure

  /** Starts recording a simulation from its next cycle: the run row and its variables.
   *
   *  @param sim the simulation
   *  @return the run's id
   */
  def start(sim: Simulation): Either[StoreFailure, Long] =
    val variables =
      sim.kind.mvs.map(d => VariableRow(d.name, "MV", d.unit, d.range)) ++
        sim.kind.pvs.map(d => VariableRow(d.name, "PV", d.unit, d.range)) ++
        // One SP row per reference: a band's two limits are two (AIACE F_0162).
        sim.controller.toVector.flatMap(_.cvs).flatMap(cv => cv.references.map(VariableRow(_, "SP", cv.unit, cv.range)))
    val meta = RunMeta(sim.kind.id, sim.controllerId, upickle.default.write(sim.plantParameters), sim.settings.seed, sim.settings.ts)
    store.startRun(meta, variables).map { id =>
      val run = (id, variables.map(v => (v.name, v.kind)))
      current = Some(run)
      writer.scheduleAtFixedRate(counted(flush(Some(run))), flushMillis, flushMillis, TimeUnit.MILLISECONDS)
      id
    }

  /** Queues a cycle; a full batch is written at once.
   *
   *  @param c the cycle
   */
  def cycle(c: Cycle): Unit = current.foreach { (id, vars) =>
    val rows = vars.flatMap { (n, kind) =>
      kind match
        case "MV" => c.applied.get(n).map(v => SampleRow(c.cycle, c.time, n, v, c.delivered.get(n), kind))
        case "PV" => c.pv.get(n).map(v => SampleRow(c.cycle, c.time, n, v, c.transmitted.get(n), kind))
        case _    => c.sp.get(n).map(v => SampleRow(c.cycle, c.time, n, v, None, kind))
    }
    val (full, lost) = synchronized {
      if pendingCycles >= maxBacklog then
        dropped += 1
        (false, dropped)
      else
        pending ++= rows
        pendingCycles += 1
        (pendingCycles >= batchCycles, 0L)
    }
    if lost > 0 then failure = Some(StoreFailure.Behind(s"the database falls behind the run: $lost cycles not recorded"))
    c.events.foreach(event(_, c.cycle))
    // The run captured when queued: a flush that ran after the detach read no run and dropped its batch (AIACE F_0094).
    if full then hand(flush(Some((id, vars))))
  }

  /** Queues an event.
   *
   *  @param e     the event
   *  @param cycle the cycle it preceded or happened in
   */
  def event(e: Event, cycle: Long): Unit = current.foreach { (id, _) =>
    hand(store.event(id, cycle, e).left.foreach(f => failure = Some(f)))
  }

  /** Queues a model the run's controller identified, swapped in or updated (AIACE Q39, AIACE F_0103).
   *
   *  @param cycle        the cycle it came in
   *  @param controllerId the controller kind
   *  @param json         the model, in the kind's format
   *  @param quality      its quality, if the controller measured one
   */
  def model(cycle: Long, controllerId: String, json: ujson.Value, quality: Option[Double]): Unit = current.foreach { (id, _) =>
    hand(store.model(id, cycle, controllerId, json, quality).left.foreach(f => failure = Some(f)))
  }

  /** A task of the writer's, counted when it ends. */
  private def counted(body: => Unit): Runnable = () => try body finally written += 1

  /** Hands a task to the writer. One arriving while the recorder stops is dropped: it would be written after the run
   *  ended, and it must never throw at the run's thread - the run halted (AIACE F_0094). */
  private def hand(task: => Unit): Unit =
    Try(writer.execute(counted(task))).failed.foreach {
      case _: java.util.concurrent.RejectedExecutionException => ()
      case other                                             => throw other
    }

  /** Writes what is queued, for the run it was queued for. */
  private def flush(run: Option[(Long, Vector[(String, String)])]): Unit =
    val batch = synchronized {
      val b = pending.toVector
      pending.clear()
      pendingCycles = 0
      b
    }
    for (id, _) <- run if batch.nonEmpty do store.append(id, batch).left.foreach(f => failure = Some(f))

  /** Writes what is queued, ends the run and stops the recorder's thread.
   *
   *  @return nothing, or the last failure of the run
   */
  def stop(): Either[StoreFailure, Unit] =
    // Detached first, so nothing new is queued for a writer about to shut down (AIACE F_0094).
    val run = current
    current = None
    val last = writer.submit(() => { flush(run); run.map((id, _) => store.endRun(id)) })
    // What is queued still runs, nothing after it. The writer waited for, so the store is not closed under a write still
    // running (AIACE F_0140): as long as it goes on finishing writes, since the queue, now closed, comes to an end.
    writer.shutdown()
    @annotation.tailrec
    def finished(seen: Long): Boolean =
      if writer.awaitTermination(stopWait, TimeUnit.MILLISECONDS) then true
      else
        val now = written
        now != seen && finished(now)
    val ended =
      if Try(finished(written)).getOrElse(false) then
        Try(last.get()).fold(e => Left(StoreFailure.Behind(s"the last writes failed: $e")), _.getOrElse(Right(()))) // get-ok: a finished Future's
      else Left(StoreFailure.Behind(s"the last writes did not finish: none ended within $stopWait ms"))
    failure.toLeft(()).flatMap(_ => ended)
