package it.grypho.scala.aiace
package http

import contract.*
import controller.configuration.ControllerKinds
import controller.tune.{Autotuned, Monitor, Promise, Tunable, Verdict}
import persistence.{Recorder, RunStore}
import plantmodel.{PlantModelKind, PlantModelRegistry}
import protocol.*
import runtime.Clock
import simulation.{Command, Cycle, Export, ParameterTarget, Runner, Scenario, Settings, Simulation, Speed}

import java.nio.file.Files
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.{ConcurrentLinkedQueue, Executors}
import scala.util.{Failure, Success, Try}

/** The one run a single-user server holds: its [[simulation.Runner]], and what the runner reported
 *  since the stream last asked. A reset replaces the run. Made by [[Session.open]].
 *
 *  @param clock the runs' clock
 *  @param store   the database runs are recorded into, if the server has one
 *  @param library the operator's scenario library, if the server has one
 *  @param plantModels the plant models a run may use
 */
final class Session private (clock: Clock, store: Option[RunStore], library: Option[app.ScenarioLibrary],
                             plantModels: PlantModelRegistry):

  private final case class Run(id: String, kind: PlantModelKind, runner: Runner)

  private val cycles             = ConcurrentLinkedQueue[Cycle]()
  private val events             = ConcurrentLinkedQueue[Event]()
  @volatile private var failure  = Option.empty[String]
  @volatile private var current  = Option.empty[Run]
  private val lock               = Object()
  @volatile private var recorder = Option.empty[Recorder]
  @volatile private var lastRun  = Option.empty[Long]
  // The run's epoch (F_0020): the clock's milliseconds at the start, so a restarted server's runs come after its last;
  // one more, at least, for each run that replaces another. Changed under the lock only.
  @volatile private var epoch    = System.currentTimeMillis()

  /** A new run's epoch, after the one replaced. */
  private def nextEpoch(): Unit = epoch = math.max(epoch + 1, System.currentTimeMillis())

  // The recording whose failure has been reported: one event each, on the run's thread only.
  @volatile private var reported = Option.empty[Recorder]

  /** Says once that the recording under way loses data: it goes on, and the page would show nothing else. */
  private def reportFailure(): Unit =
    for
      rec <- recorder if !reported.exists(_ eq rec)
      why <- rec.lastFailure
    do
      reported = Some(rec)
      note(Session.recording(s"the recording loses data: $why"))

  private val listener = Runner.Listener(
    c => { cycles.add(c); recorder.foreach(_.cycle(c)); reportFailure(); recordModel(c); autotuneAfter(c); monitorAfter(c) },
    e => { events.add(e); recorder.foreach(r => r.event(e, current.fold(0L)(_.runner.current.cycle))) },
    f => failure = Some(f))

  // Autotuning: one search at a time, off the run's thread - the tuning in force keeps controlling.
  private val tuner = Executors.newSingleThreadExecutor { r =>
    val t = Thread(r, "aiace-autotune")
    t.setDaemon(true)
    t
  }
  private val tuning = AtomicBoolean(false)
  // The performance monitor: stepped on the run's thread, promised from the tuner's.
  private val monitor = java.util.concurrent.atomic.AtomicReference(Monitor())
  // The search under way, if any: cancelled by Stop, a reset, an import or the session's close.
  @volatile private var search = Option.empty[java.util.concurrent.Future[Unit]]

  /** Stops the search under way, if any: its thread interrupted, it ends at its next evaluation; the flag is free at
   *  once, so the next search queues behind it on the one tuner thread.
   *
   *  @return whether one was under way
   */
  private def stopSearch(): Boolean =
    val under = search.exists(f => !f.isDone)
    search.foreach(_.cancel(true))
    search = None
    under

  private def note(e: Event): Unit = listener.event(e)

  /** Records the model a cycle's controller identified, swapped in or updated, from its snapshot - the
   *  kind's own format, as an export carries it: its `model`, and its `quality` if it has one. Read on the run's
   *  thread, so the controller is the one that cycle left. */
  private def recordModel(c: Cycle): Unit =
    if c.events.exists(e => e.source == EventSource.Controller && Session.ModelEvents.contains(e.kind)) then
      for
        rec   <- recorder
        r     <- current
        sim    = r.runner.current
        ctl   <- sim.controller
        id    <- sim.controllerId
        snap  <- ctl.snapshot.objOpt
        model <- snap.get("model").filterNot(_.isNull)
      do rec.model(c.cycle, id, model, snap.get("quality").flatMap(_.numOpt))

  /** Autotunes when the cycle's controller identified a model in Learn, or swapped one in Hybrid, as its
   *  parameters ask (after Learn on, after a swap off), and only while adaptation is allowed. */
  private def autotuneAfter(c: Cycle): Unit =
    val kinds = c.events.filter(_.source == EventSource.Controller).flatMap(e => EventKind.of(e.kind)).toSet
    if kinds(EventKind.ModelIdentified) || kinds(EventKind.ModelSwapped) then
      current.foreach { r =>
        val sim = r.runner.current
        sim.controller.collect { case t: Tunable => t }.foreach { t =>
          val s = t.autotuneSettings(sim.controllerParameters)
          if s.selfStarted(kinds(EventKind.ModelIdentified), kinds(EventKind.ModelSwapped), sim.adaptation) then
            autotune(EventSource.Controller).left.foreach(why => note(Event.of(EventSource.Controller, EventKind.AutotuneRefused, why)))
        }
      }

  /** Steps the performance monitor on a cycle: a cycle counts in Auto, every MV following the controller, in
   *  Control or Hybrid, the model judged good. A degraded window starts autotuning where adaptation is allowed, and
   *  only says so otherwise. */
  private def monitorAfter(c: Cycle): Unit =
    current.foreach { r =>
      val sim = r.runner.current
      sim.controller.collect { case t: Tunable => t }.foreach { t =>
        val values  = sim.controllerParameters
        val excused = Option.when(sim.station != Station.Auto || sim.manualMvs.nonEmpty)("an MV in Manual")
          .orElse(Option.when(sim.mode != Mode.Control && sim.mode != Mode.Hybrid)(s"in ${sim.mode}"))
          .orElse(t.modelDoubt)
        val settings = t.monitorSettings(values)
        val sample   = Monitor.sample(sim.controller.fold(Vector.empty)(_.cvs), r.kind.mvs, c.transmitted, c.sp, c.applied,
                                      t.defaultSetpoints)
        val verdict  = Session.step(monitor, _.observe(sample, excused, t.tunedOn, values, sim.controller.fold(Vector.empty)(_.cvs),
                                                       r.kind.mvs, settings, t.monitorScore(_, values)))
        verdict.foreach(v => lastVerdict = Some(v))
        verdict.collect { case Verdict.Degraded(achieved, promised) =>
          def show(x: Double) = "%.4g".formatLocal(java.util.Locale.ROOT, x)
          val said = s"the loop scored ${show(achieved)} over its last ${settings.window} cycles, " +
                     s"against the ${show(promised)} its tuning promised"
          if sim.adaptation then
            note(Event.of(EventSource.Controller, EventKind.PerformanceDegraded, s"$said: autotuning"))
            autotune(EventSource.Controller).left.foreach(why => note(Event.of(EventSource.Controller, EventKind.AutotuneRefused, why)))
          else note(Event.of(EventSource.Controller, EventKind.PerformanceDegraded, s"$said: autotuning advised, adaptation is withheld"))
        }
      }
    }

  /** The last verdict the monitor gave, for the tests and the logs. */
  @volatile private[http] var lastVerdict = Option.empty[Verdict]

  /** Promises a score for the tuning in force, as an autotuning would: for the tests.
   *
   *  @param score the score promised
   *  @return nothing, or why there is no promise to make
   */
  private[http] def promise(score: Double): Either[String, Unit] =
    for
      r     <- run
      sim    = r.runner.current
      model <- sim.controller.collect { case t: Tunable => t }.flatMap(_.tunedOn).toRight("no model")
    yield monitor.set(Monitor().promised(Promise(score, model, sim.controllerParameters)))

  /** Starts autotuning the run's controller on its identified model: the search runs on its own thread, and
   *  a tuning better than the one in force is applied as controller parameters - bumplessly, since the tuning is
   *  read from them every cycle. Its start and end are events.
   *
   *  @param source who asked
   *  @return nothing, or why it cannot start
   */
  private[http] def autotune(source: EventSource): Either[String, Unit] =
    val ready = for
      r      <- run
      sim     = r.runner.current
      ctl    <- sim.controller.collect { case t: Tunable => t }.toRight("the controller has no autotuning: bind a kind that has it, the PID for one")
      model  <- ctl.tunedOn.toRight("no model to tune on: Learn one, or load one")
      script <- app.Tuning.shipped(sim)
      s       = ctl.autotuneSettings(sim.controllerParameters)
      _      <- Either.cond(tuning.compareAndSet(false, true), (), "autotuning is already running")
    yield (r, sim, ctl, model, script, s)
    ready.flatMap { (r, sim, ctl, model, script, s) =>
      def searching(): Unit =
        try
          // Said when it starts, not before: a task the closing session rejects leaves no "running" behind.
          note(Event.of(source, EventKind.AutotuneStarted,
            s"autotuning: at most ${s.evaluations} closed-loop simulations of '${app.Tuning.ScenarioId}' on the identified model"))
          val result   = Try(ctl.autotune(sim.controllerParameters, script, sim.settings.measurementNoise, sim.settings.seed, s))
          val sameRun  = current.exists(_ eq r)
          val modelNow = r.runner.current.controller.collect { case t: Tunable => t.tunedOn }.flatten
          val (event, apply) = Session.outcome(result, sameRun, sameModel = modelNow.exists(_ eq model))
          apply.foreach(c => r.runner.submit(c, EventSource.Controller))
          note(event)
          // The promise of the tuning in force from now: the one found if applied, else the one kept.
          result.toOption.flatMap(_.toOption).filter(_ => sameRun && modelNow.exists(_ eq model)).foreach { a =>
            val kept = ParameterValues(sim.controllerParameters.byName.filter((n, _) => a.values.byName.contains(n)))
            val p = if apply.isDefined then Promise(a.after, model, a.values) else Promise(a.before, model, kept)
            monitor.updateAndGet(_.promised(p))
          }
        catch case _: InterruptedException =>
          // Stopped: said to the run it tuned only - a reset's new run hears nothing of the old search.
          if current.exists(_ eq r) then
            note(Event.of(EventSource.User, EventKind.AutotuneStopped, "autotuning stopped: the tuning in force is kept"))
      // A search queued for a run since replaced never starts: the new run hears nothing of it.
      val task: Runnable = () => if current.exists(_ eq r) then searching()
      // The flag is freed when the search ends or is cancelled, even before it started.
      val future = new java.util.concurrent.FutureTask[Unit](task, ()):
        override def done(): Unit = tuning.set(false)
      Try(tuner.execute(future)).toEither.map(_ => search = Some(future)).left.map { e =>
        tuning.set(false)
        s"autotuning cannot start: ${e.getMessage}"
      }
    }

  private def startRecording(): Either[String, Unit] =
    for
      db  <- store.toRight("no database: the server could not open it, and its console says why")
      run <- current.toRight("no run")
      rec  = Recorder(db)
      id  <- rec.start(run.runner.current).left.map(_.toString)
    yield
      recorder = Some(rec)
      lastRun = Some(id)

  private def stopRecording(): Either[String, Unit] =
    // The listener lets go of the recorder before it stops.
    val rec = recorder
    recorder = None
    rec.map(_.stop().left.map(_.toString)).getOrElse(Right(()))

  private def launch(id: String, ts: Double, seed: Long, controllerId: Option[String],
                     prepare: Simulation => (Simulation, Vector[Event])): Either[String, (Run, Vector[Event])] =
    for
      kind  <- plantModels.load(id).left.map(fs => s"plant model '$id': ${fs.mkString("; ")}")
      plant <- kind.instantiate(ParameterValues.empty).left.map(_.toString)
      ck    <- controllerId.fold(Right(None))(c => app.Controllers.kinds.get(c).map(Some(_)).toRight(s"no controller kind '$c'"))
      // The controller's sample time is the run's (its move bounds are a rate times it), when its schema has one.
      runTs  = ParameterValues(ck.filter(_.parameters.specs.exists(_.name == "ts")).fold(Map.empty)(_ => Map("ts" -> ParameterValue.Real(ts))))
      values <- ck.fold(Right(ParameterValues.empty))(k => k.parameters.validate(runTs).left.map(fs => s"controller: ${fs.mkString(", ")}"))
      ctl   <- ck.fold(Right(None))(k => k.bind(kind.mvs, kind.pvs, values).map(Some(_)).left.map(f => s"controller: $f"))
      sim   <- Simulation.start(kind, plant, ctl, Settings(ts = ts, seed = seed),
                                controllerSchema = ck.fold(ParameterSchema.empty)(_.parameters),
                                controllerParameters = values, controllerId = ck.map(_.id)).left.map(_.toString)
    yield
      val (prepared, said) = prepare(sim)
      val runner = Runner(prepared, clock, listener)
      runner.start()
      (Run(id, kind, runner), said)

  private[http] def reset(id: String, ts: Double, seed: Long, controller: Option[String] = None,
                          keep: Set[Keep] = Set.empty): Either[String, Unit] = lock.synchronized {
    val old = current.map(_.runner.current)
    launch(id, ts, seed, controller, Session.carry(old, _, keep)).map { (next, said) =>
      val recording = recorder.isDefined
      // The run's thread first: its last cycle may still start a search, which the stop then cancels.
      current.foreach(_.runner.stop())
      stopSearch()
      val stopped = stopRecording()
      cycles.clear()
      events.clear()
      failure = None
      current = Some(next)
      nextEpoch()
      monitor.set(Monitor())
      said.foreach(note)
      // The new run is in place: what the recording answers is an event, never a refusal of the Reset.
      stopped.left.foreach(why => note(Session.recording(s"the recording did not end cleanly: $why")))
      // A reset is a new run: recording, if on, goes on into a new run row.
      if recording then startRecording().left.foreach(why => note(Session.recording(s"the new run is not recorded: $why")))
    }
  }

  private def run: Either[String, Run] = current.toRight("no run")

  private def setting(s: Speed): Option[SpeedSetting] = s match
    case Speed.PerSecond(r) => Some(SpeedSetting.PerSecond(r))
    case Speed.Unthrottled  => Some(SpeedSetting.Unthrottled)
    case Speed.Paused       => None

  /** The run as the page draws it. */
  def state: Either[String, RunState] = run.map { r =>
    val sim = r.runner.current
    RunState(r.id, r.kind.name, r.kind.diagram, r.kind.mvs, r.kind.pvs, sim.controller.map(_.cvs).getOrElse(Vector.empty),
             r.kind.phases, r.kind.parameters, sim.plantParameters, sim.controllerId, sim.cycle, sim.phase, sim.station, sim.mode,
             r.runner.speed != Speed.Paused, setting(r.runner.speed), sim.settings.ts, sim.settings.seed,
             sim.settings.measurementNoise, sim.settings.actuatorNoise, sim.sp, sim.manual, sim.applied, r.runner.overruns,
             recorder.isDefined, lastRun, store.map(_.describe),
             app.Controllers.offered().map(p => KindChoice(p.id, p.label)),
             sim.controllerSchema, sim.controllerParameters, app.Scenarios.ids, sim.adaptation, sim.excitation,
             sim.manualMvs.toVector.sorted, libraryState(sim), plantModels.ids, epoch)
  }

  private def lib: Either[String, app.ScenarioLibrary] =
    library.toRight("no scenario library: the server has no database directory")

  /** A scenario document checked against a run, under [[simulation.Scenario.MaxEvents]] and
   *  [[simulation.Scenario.MaxCycle]]. */
  private def checked(text: String, sim: Simulation): Either[String, Scenario] =
    Scenario.load(text, app.Scenarios.context(sim)).left.map(_.map(Scenario.describe).mkString("; "))

  /** The library's scenarios, each checked against the run: one that does not fit carries why. A file is read
   *  and checked again only when it or the run's context changed: the page asks for the state up to 10 times a
   *  second. */
  private def libraryState(sim: Simulation): Vector[LibraryScenario] =
    library.fold(Vector.empty)(_.checked(app.Scenarios.context(sim))(checked(_, sim).left.toOption).map(LibraryScenario(_, _)))

  /** Plays a scenario the operator uploaded: checked against the run exactly as a shipped one, it replaces
   *  the one playing. Asked to, it is then saved into the library under its file's name - the name checked
   *  before it plays; a save that fails after it played is said as an event.
   *
   *  @param text the document
   *  @param save the file's name, to save it under its stem made a library name
   *  @return nothing, or every reason it is refused
   */
  def playUploaded(text: String, save: Option[String] = None): Either[String, Unit] =
    val target = save.fold(Right(None)) { file =>
      val name = app.ScenarioLibrary.nameOf(file)
      lib.flatMap(l => Either.cond(app.ScenarioLibrary.valid(name), Some((l, name)), s"'$file' gives no scenario name: name the file with letters or digits"))
    }
    for
      to <- target
      r  <- run
      s  <- checked(text, r.runner.current)
    yield
      r.runner.load(s)
      to.foreach { (l, name) =>
        val said = l.save(name, text).fold(identity, _ => s"scenario '$name' saved to the library")
        note(Event.of(EventSource.User, EventKind.ScenarioLibrary, said))
      }

  /** The run's whole state as the export document, indented for a human reader. */
  def exportDocument: Either[String, String] =
    run.map(r => Export.document(r.runner.current, Build.version, recorder.isDefined).render(indent = 2))

  /** A run from an exported document, replacing the current one - only once all of it checks. It arrives
   *  paused; recording is off and no scenario is resumed, which the `import` event says.
   *
   *  @param text the document
   *  @return nothing, or every reason it is refused
   */
  def importDocument(text: String): Either[String, Unit] = lock.synchronized {
    for
      json <- Try(ujson.read(text)).toEither.left.map(e => s"not JSON: ${e.getMessage}")
      sim  <- Export.restore(json, Export.Registry(id => plantModels.load(id).toOption, id => app.Controllers.kinds.get(id)))
                .left.map(_.mkString("; "))
    yield
      // The run's thread first: its last cycle may still start a search, which the stop then cancels.
      current.foreach(_.runner.stop())
      stopSearch()
      val ended = stopRecording()
      cycles.clear()
      events.clear()
      failure = None
      ended.left.foreach(why => note(Session.recording(s"the recording did not end cleanly: $why")))
      val runner = Runner(sim, clock, listener)
      runner.start()
      current = Some(Run(sim.kind.id, sim.kind, runner))
      nextEpoch()
      monitor.set(Monitor())
      events.add(Event.of(EventSource.User, EventKind.Import,
        s"run imported at cycle ${sim.cycle}: paused, recording off, no scenario resumed", ujson.Null))
      ()
  }

  /** A recorded run as a wide CSV, written to a temporary file that is handed to `send` and then deleted: the
   *  file holds the run, not memory, and the store is not held while a client reads it.
   *
   *  @param run  the run's database id
   *  @param send what to do with the file, e.g. copy it to a response
   *  @return what `send` gave, or why there is no file
   */
  def csv[A](run: Long)(send: java.nio.file.Path => A): Either[String, A] =
    store.toRight("no database").flatMap { db =>
      val file = Files.createTempFile("aiace-run", ".csv")
      try db.exportCsv(run, file).left.map(_.toString).map(_ => send(file))
      finally Files.deleteIfExists(file)
    }

  /** The recorded runs, oldest first, as the Compare drawer lists them. */
  def runs: Either[String, Vector[RecordedRun]] =
    store.toRight("no database").flatMap(_.runs.left.map(_.toString)).map(_.map(r =>
      RecordedRun(r.id, r.startedAt, r.plantModelId, r.controllerId, r.cycles, r.scenario)))

  /** Chosen variables of a recorded run, at most [[Session.SeriesPoints]] cycles of it.
   *
   *  @param run     the run's database id
   *  @param columns the columns, named as the CSV's headers
   *  @return the series, or why there is none
   */
  def series(run: Long, columns: Vector[String]): Either[String, RunSeries] =
    store.toRight("no database").flatMap(_.series(run, columns, Session.SeriesPoints).left.map(_.toString)).map { s =>
      RunSeries(s.run, s.every, s.cycles, s.columns.zip(s.values).map { case ((column, v), values) =>
        SeriesColumn(column, v.name, v.kind, v.unit, v.range, values)
      })
    }

  /** The plant model's P&ID, if it ships one, with its content type: from the provider that offers it. */
  def diagram: Option[(Array[Byte], String)] =
    for
      r     <- current
      name  <- r.kind.diagram
      bytes <- plantModels.diagram(r.id, name)
    yield (bytes, Api.contentType(name))

  /** A command from the browser. A simulation command is validated against the run as it is, then queued
   *  for the next pause between cycles; if the run changed in between, its refusal reaches the stream as an
   *  event.
   *
   *  @param command the command
   *  @return nothing, or why it is refused
   */
  def command(command: ClientCommand): Either[String, Unit] =
    def submit(c: Command): Either[String, Unit] = run.flatMap { r =>
      r.runner.current.command(c, EventSource.User).left.map(_.toString).map(_ => r.runner.submit(c, EventSource.User))
    }
    command match
      case ClientCommand.Run(SpeedSetting.PerSecond(n)) if !(n > 0 && n.isFinite) => Left(s"speed $n: not a positive number")
      case ClientCommand.Run(s) => run.map { r =>
        failure = None
        r.runner.speed = s match
          case SpeedSetting.PerSecond(n) => Speed.PerSecond(n)
          case SpeedSetting.Unthrottled  => Speed.Unthrottled
      }
      case ClientCommand.Pause               => run.map(_.runner.speed = Speed.Paused)
      case ClientCommand.Step                => run.map(_.runner.stepOnce())
      case ClientCommand.Reset(id, ts, seed, c, k) => reset(id, ts, seed, c, k)
      case ClientCommand.SetStation(s)       => submit(Command.SetStation(s))
      case ClientCommand.SetMode(m)          => submit(Command.SetMode(m))
      case ClientCommand.SetAdaptation(on)   => submit(Command.SetAdaptation(on))
      case ClientCommand.SetExcitation(on)   => submit(Command.SetExcitation(on))
      case ClientCommand.SetSetpoint(n, v)   => submit(Command.SetSetpoint(n, v))
      case ClientCommand.SetSetpoints(m)     => submit(Command.SetSetpoints(m))
      case ClientCommand.SetManualMv(n, v)   => submit(Command.SetManualMv(n, v))
      case ClientCommand.SetMvStation(n, s)  => submit(Command.SetMvStation(n, s))
      case ClientCommand.EnterPhase(n)       => submit(Command.EnterPhase(n))
      case ClientCommand.SetNoise(m, a)      => submit(Command.SetNoise(m, a))
      case ClientCommand.SetOffset(n, v)     => submit(Command.SetOffset(n, v))
      case ClientCommand.PlayScenario(id) =>
        run.flatMap(r => app.Scenarios.load(id, r.runner.current).left.map(_.mkString("; ")).map(r.runner.load))
      case ClientCommand.PlayLibraryScenario(name) =>
        for
          l <- lib
          r <- run
          t <- l.text(name)
          s <- checked(t, r.runner.current).left.map(why => s"library scenario '$name': $why")
        yield r.runner.load(s)
      case ClientCommand.DeleteLibraryScenario(name) =>
        lib.flatMap(_.delete(name)).map(_ => note(Event.of(EventSource.User, EventKind.ScenarioLibrary, s"scenario '$name' deleted from the library")))
      case ClientCommand.Autotune            => autotune(EventSource.User)
      case ClientCommand.StopAutotune        => Either.cond(stopSearch(), (), "no autotuning is running")
      case ClientCommand.SetRecording(true)  => lock.synchronized(if recorder.isDefined then Right(()) else startRecording())
      case ClientCommand.SetRecording(false) => lock.synchronized(stopRecording())
      case ClientCommand.SetParameter(t, n, v) =>
        (t match
          case "plant"      => Right(ParameterTarget.Plant)
          case "controller" => Right(ParameterTarget.Controller)
          case other        => Left(s"parameter target '$other': plant or controller")
        ).flatMap(target => submit(Command.SetParameter(target, n, v)))

  /** What happened since the last call, as one stream message: at most `maxCycles` cycles, the latest.
   *
   *  @param maxCycles the most cycles a message carries
   */
  def drain(maxCycles: Int): StreamMessage =
    // Read before the queues: a run that replaces another starts paused, so what they hold is the epoch's read here.
    val e    = epoch
    val all  = Iterator.continually(Option(cycles.poll())).takeWhile(_.isDefined).flatten.toVector
    val evs  = Iterator.continually(Option(events.poll())).takeWhile(_.isDefined).flatten.toVector
    val kept = all.takeRight(maxCycles)
    val r    = current
    StreamMessage(kept.map(Session.sample), evs, r.exists(_.runner.speed != Speed.Paused), r.flatMap(x => setting(x.runner.speed)),
                  r.map(_.runner.overruns).getOrElse(0L), (all.size - kept.size).toLong, failure, e)

  /** Stops the run's thread, ends a recording, and closes the database. */
  def close(): Unit = lock.synchronized {
    tuner.shutdownNow()
    current.foreach(_.runner.stop())
    current = None
    stopRecording().left.foreach(why => System.err.println(s"${Aiace.name}: the recording did not end cleanly: $why"))
    store.foreach(_.close())
  }

/** Opening a session. */
object Session:

  /** The most cycles a run's series carries to the page: a chart's width in points. */
  val SeriesPoints = 2000

  /** One step of the monitor held in `ref`: the run's thread is the only one stepping it, so a step is lost
   *  only to a promise made meanwhile on the tuner's thread - which starts a fresh window anyway.
   *
   *  @param ref  the monitor
   *  @param step the step
   *  @return the step's verdict, if it ended a window and was kept
   */
  private[http] def step(ref: java.util.concurrent.atomic.AtomicReference[Monitor],
                         step: Monitor => (Monitor, Option[Verdict])): Option[Verdict] =
    val before    = ref.get // get-ok: AtomicReference.get, not Option.get
    val (next, v) = step(before)
    if ref.compareAndSet(before, next) then v else None

  /** A session running a plant model, paused, at Ts 1 s and seed 0.
   *
   *  @param plantModel  the plant model's id
   *  @param clock       the clock
   *  @param store       the database to record into, if any; the session closes it
   *  @param library     the operator's scenario library, if any
   *  @param plantModels the plant models a run may use: those installed by default
   *  @return the session, or why the plant model cannot run
   */
  def open(plantModel: String, clock: Clock = Clock.system, store: Option[RunStore] = None,
           library: Option[app.ScenarioLibrary] = None,
           plantModels: PlantModelRegistry = PlantModelRegistry.installed): Either[String, Session] =
    val s = Session(clock, store, library, plantModels)
    s.reset(plantModel, 1.0, 0L).map(_ => s)

  /** The new run with what a Reset keeps of the old one: each value applied as the command that sets it, so
   *  that the new run validates it - one that no longer fits (another controller's CVs, a range) is refused there with
   *  its reason, never dropped silently. Only values that differ from the new run's are applied; the MVs and the plant
   *  model's parameters need the same plant model, the controller's parameters the same kind. Ts and the seed are the
   *  Reset's own fields; the identified model is not carried.
   *
   *  @param old  the run replaced, if any
   *  @param sim  the new run, at cycle 0
   *  @param keep what to keep
   *  @return the new run and the events of what was kept or refused
   */
  private[http] def carry(old: Option[Simulation], sim: Simulation, keep: Set[Keep]): (Simulation, Vector[Event]) =
    def changed(from: ParameterValues, to: ParameterValues, except: Set[String]) =
      from.byName.toVector.filter((n, v) => !except(n) && !to.byName.get(n).contains(v)).sortBy(_._1)
    val commands = old.toVector.flatMap { o =>
      val samePlant = o.kind.id == sim.kind.id
      val sameKind  = o.controllerId.isDefined && o.controllerId == sim.controllerId
      Vector(
        Option.when(keep(Keep.Setpoints) && o.sp.byName.nonEmpty)(Vector(Command.SetSetpoints(o.sp.byName))),
        // The MVs in manual go with the operator's values, stations first so the values land on them.
        Option.when(keep(Keep.ManualMvs) && samePlant)(
          o.manualMvs.toVector.sorted.map(Command.SetMvStation(_, Station.Manual)) ++
          o.manual.byName.toVector.filter((n, v) => !sim.manual.get(n).contains(v)).sortBy(_._1).map(Command.SetManualMv(_, _))),
        Option.when(keep(Keep.PlantParameters) && samePlant)(
          changed(o.plantParameters, sim.plantParameters, Set.empty).map((n, v) => Command.SetParameter(ParameterTarget.Plant, n, v))),
        Option.when(keep(Keep.ControllerParameters) && sameKind)(
          changed(o.controllerParameters, sim.controllerParameters, Set("ts")).map((n, v) => Command.SetParameter(ParameterTarget.Controller, n, v)))
      ).flatten.flatten
    }
    val (modelled, modelSaid) = old.filter(_ => keep(Keep.Model)).fold((sim, Vector.empty[Event]))(keptModel(_, sim))
    commands.foldLeft((modelled, modelSaid)) { case ((s, said), c) =>
      s.command(c, EventSource.User) match
        case Right((next, e)) => (next, said :+ e)
        case Left(f)          => (s, said :+ Simulation.refused(c, f, EventSource.User))
    }

  /** The new run's controller restored from the old one's snapshot, its model and history with it, under the new
   *  run's parameters - only for the same controller kind and Ts, the model's sample time; otherwise the new
   *  run keeps its fresh controller and an event says why.
   */
  private def keptModel(old: Simulation, sim: Simulation): (Simulation, Vector[Event]) =
    def refused(why: String) = (sim, Vector(Event.of(EventSource.User, EventKind.Refused, s"identified model not kept: $why")))
    (old.controller, sim.controllerId.flatMap(id => app.Controllers.kinds.get(id))) match
      case (Some(c), Some(kind)) if c.hasModel && old.controllerId == sim.controllerId && old.settings.ts == sim.settings.ts =>
        kind.restore(c.snapshot, sim.kind.mvs, sim.kind.pvs, sim.controllerParameters) match
          case Right(restored) =>
            (sim.withController(restored), Vector(Event.of(EventSource.User, EventKind.Import, "identified model kept from the last run")))
          case Left(f) => refused(f.toString)
      case (None, _)                                  => (sim, Vector.empty)
      case (Some(c), _) if !c.hasModel                => (sim, Vector.empty)
      case _ if old.controllerId != sim.controllerId  => refused("another controller kind")
      case _ if old.settings.ts != sim.settings.ts    => refused(s"Ts changed from ${old.settings.ts} s")
      case _                                          => (sim, Vector.empty)

  /** The controller's events that put a new model in force, the open ones and those the kinds installed declare: each
   *  is recorded with the model. */
  private val ModelEvents: Set[String] =
    (EventKind.values.toVector ++ ControllerKinds.installed.all.flatMap(_.events)).filter(_.newModel).map(_.wire).toSet

  /** What a finished autotuning reports, and the command that applies its tuning if it is to be applied - a
   *  decision of its own, so that the cases are tested without a 90-second search.
   *
   *  @param result    the search's answer, or what it threw
   *  @param sameRun   whether the run it tuned is still the session's
   *  @param sameModel whether that run's controller still has the model it was tuned on (Hybrid may swap it)
   */
  private[http] def outcome(result: Try[Either[String, Autotuned]], sameRun: Boolean, sameModel: Boolean): (Event, Option[Command]) =
    def event(kind: EventKind, message: String, data: ujson.Value = ujson.Null) = Event.of(EventSource.Controller, kind, message, data)
    result match
      case Failure(e)         => (event(EventKind.AutotuneRefused, s"autotuning failed: $e"), None)
      case Success(Left(why)) => (event(EventKind.AutotuneRefused, why), None)
      case Success(Right(a)) =>
        val how  = s"${a.evaluations} evaluations${if a.converged then "" else ", the budget reached"}"
        val data = ujson.Obj("before" -> a.before, "after" -> a.after, "evaluations" -> a.evaluations)
        if !a.better then (event(EventKind.AutotuneDone, s"no tuning better than the one in force found ($how): J ${a.before}", data), None)
        else if !sameRun then (event(EventKind.AutotuneDone, s"best tuning found ($how), not applied: the run was replaced", data), None)
        else if !sameModel then
          (event(EventKind.AutotuneDone, s"best tuning found ($how), not applied: the model changed while it ran - autotune again", data), None)
        else (event(EventKind.AutotuneDone, s"best tuning found ($how): J ${a.before} -> ${a.after}, applied", data),
              Some(Command.SetParameters(ParameterTarget.Controller, a.values.byName)))

  /** The event of a recording in trouble. */
  private def recording(why: String): Event = Event.of(EventSource.User, EventKind.Recording, why)

  private def sample(c: Cycle): CycleSample =
    CycleSample(c.cycle, c.time, c.commanded, c.applied, c.delivered, c.pv, c.transmitted, c.sp, c.alarms, c.status,
                c.proposed, c.events)
