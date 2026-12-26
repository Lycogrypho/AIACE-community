package it.grypho.scala.aiace
package simulation

import contract.*
import plantmodel.{PlantModel, PlantModelFailure, PlantModelKind, StepFailure}
import it.grypho.scala.leonardo.probability.{DistKind, _Distribution, drawSamples}

/** How a run is simulated (AIACE Q3, AIACE Q4, AIACE O35).
 *
 *  @param ts               the sample time: plant time per cycle, in seconds
 *  @param measurementNoise the PVs' noise, sigma as a fraction of each PV's range; 0 is Ideal
 *  @param actuatorNoise    the MVs' noise on their way to the plant model, as a fraction of each MV's range
 *  @param seed             the run's seed: the noise is a function of it and the cycle, so a run replays exactly
 *  @param rates            rate limits overriding the MV descriptors', in units per second (AIACE O35)
 */
final case class Settings(ts: Double = 1.0, measurementNoise: Double = 0.0, actuatorNoise: Double = 0.0, seed: Long = 0L,
                          rates: Map[String, Double] = Map.empty)

/** The bounds a run's settings keep, defined once (F_0019): a run starts, is Reset and is imported within the same ones, so
 *  every run exported imports again. */
object Settings:
  /** The sample time, s: the PID's `ts` range. */
  val TsRange: ValueRange = ValueRange(0.001, 3600)
  /** A rate limit, in the MV's units per second. */
  val RateRange: ValueRange = ValueRange(1e-9, 1e9)

/** Something the user or a scenario does to a run, applied between cycles (AIACE Q21, AIACE Q24). */
enum Command:
  /** Auto or Manual (AIACE Q12). */
  case SetStation(station: Station)
  /** Off, Learn, Control or Hybrid. */
  case SetMode(mode: Mode)
  /** Whether the controller may change its model or tuning by itself (AIACE F_0163, the PLC's `adaptation.allowed`). */
  case SetAdaptation(allowed: Boolean)
  /** Whether the controller may excite the MVs (AIACE F_0163, the PLC's `excitation.allowed`). */
  case SetExcitation(allowed: Boolean)
  /** A setpoint or limit of one of the controller's CVs. */
  case SetSetpoint(name: String, value: Double)
  /** Setpoints or limits of several CVs, applied together between two cycles: all or none (AIACE F_0150). */
  case SetSetpoints(values: Map[String, Double])
  /** A command applied only while the controller has no model: a scenario's `unless: model` (AIACE F_0152). */
  case UnlessModel(command: Command)
  /** The operator's value of an MV, applied in Manual, or in Auto while that MV is in manual. */
  case SetManualMv(name: String, value: Double)
  /** One MV's station (AIACE F_0032): in manual it takes the operator's value while the others follow the controller in
   *  Auto. Beside the global station (decision 1): global Manual puts every MV in manual, these refine Auto. */
  case SetMvStation(name: String, station: Station)
  /** Move to a phase of the plant model (AIACE O37). */
  case EnterPhase(name: String)
  /** The two noise levels (AIACE Q4). */
  case SetNoise(measurement: Double, actuator: Double)
  /** An additive offset on a transmitted PV, in the link like noise: a scripted disturbance (AIACE Q21). */
  case SetOffset(name: String, value: Double)
  /** A parameter of the plant model or of the controller, during the run (AIACE Q21). */
  case SetParameter(target: ParameterTarget, name: String, value: ParameterValue)
  /** Several parameters at once, judged and applied together: a set valid as a whole may pass through invalid
   *  intermediate sets one value at a time (autotuning's Np and Nc, AIACE F_0052). */
  case SetParameters(target: ParameterTarget, values: Map[String, ParameterValue])

/** Whose parameter a [[Command.SetParameter]] changes: `plant.` or `controller.` in a scenario (AIACE Q21). */
enum ParameterTarget:
  /** The plant model's. */
  case Plant
  /** The controller's. */
  case Controller

/** Why a command was refused. */
enum CommandFailure:
  /** No MV, PV or CV of that name, as the command needs. */
  case UnknownVariable(name: String)
  /** The value lies outside the variable's range, or is not finite. */
  case OutOfRange(name: String, value: Double, range: ValueRange)
  /** The plant model has no phase of that name. */
  case UnknownPhase(name: String)
  /** Auto without a controller. */
  case NoController
  /** Auto in a phase that holds the station in Manual. */
  case PhaseHoldsManual(phase: String)
  /** A noise level outside `[0, 0.5]`. */
  case InvalidNoise(level: Double)
  /** Parameters refused by the plant model's or the controller's schema. */
  case Parameters(failures: Vector[ParameterFailure])
  /** The plant model refused a change for another reason, said in one line. */
  case Plant(detail: String)
  /** A batch with nothing in it. */
  case Empty
  /** A batch refused whole, with every reason (AIACE F_0150). */
  case Several(failures: Vector[CommandFailure])

/** Why a simulation could not start or step. */
enum SimulationFailure:
  /** The plant model refused its step. */
  case Plant(failure: StepFailure)
  /** Leonardo's sampler refused the noise draws. */
  case Noise(detail: String)
  /** The settings are not usable. */
  case Invalid(detail: String)

/** One cycle as it happened: what the database records and the UI draws (AIACE Q6, AIACE Q22).
 *
 *  @param cycle       the cycle number, from 0
 *  @param time        the plant time at its end, in seconds
 *  @param commanded   the MVs the actuators headed for
 *  @param applied     the actuator positions after the rate limits: what the controller is told
 *  @param delivered   what the plant model received, actuator noise included
 *  @param pv          the PVs, true values
 *  @param transmitted the PVs as the controller received them: noise and offsets, clipped to the ranges
 *  @param sp          the setpoints in force
 *  @param alarms      the plant model's alarms
 *  @param status      the controller's status, if there is a controller
 *  @param proposed    the controller's MVs, applied only in Auto
 *  @param events      what happened during the cycle
 */
final case class Cycle(cycle: Long, time: Double, commanded: Values, applied: Values, delivered: Values, pv: Values,
                       transmitted: Values, sp: Values, alarms: Map[String, Boolean], status: Option[ControllerStatus],
                       proposed: Values, events: Vector[Event])

/** A run of a plant model and, optionally, a controller: an immutable value; `step` returns the next one
 *  (AIACE DesignNotes Q3, AIACE Q35).
 *
 *  @param kind                 the plant model's kind: descriptors and phases
 *  @param plant                the plant model
 *  @param controller           the controller, if one is bound
 *  @param controllerId         its kind's id, which an export names (AIACE F_0025)
 *  @param settings             the simulation's settings
 *  @param cycle                the next cycle's number
 *  @param phase                the plant model's phase, if it has phases
 *  @param station              Auto or Manual
 *  @param mode                 the mode asked of the controller
 *  @param applied              the actuator positions
 *  @param commanded            the MVs the actuators head for
 *  @param manual               the operator's MVs
 *  @param sp                   the setpoints
 *  @param offsets              the link offsets on the PVs
 *  @param plantParameters      the plant model's parameters in force, for the export (AIACE F_0025)
 *  @param controllerSchema     the controller's parameters, as its kind declares them, to validate changes
 *  @param controllerParameters the controller's parameters, live
 *  @param raised               the alarms raised at the last cycle, to report each rise once
 *  @param results              the jobs the controller handed back last cycle, run - synchronously, so a run is
 *                              reproducible - for the next cycle's input (AIACE F_0161); not in the export, as the
 *                              controller's Learn and Hybrid progress are not
 *  @param adaptation           whether the controller may change its model or tuning by itself (AIACE F_0163)
 *  @param excitation           whether the controller may excite the MVs (AIACE F_0163)
 *  @param manualMvs            the MVs in manual (AIACE F_0032): in Auto each takes the operator's value from `manual`; kept
 *                              through global Manual and back
 */
final case class Simulation private (kind: PlantModelKind, plant: PlantModel, controller: Option[Controller],
                                     controllerId: Option[String], settings: Settings, cycle: Long, phase: Option[String], station: Station,
                                     mode: Mode, applied: Values, commanded: Values, manual: Values, sp: Values,
                                     offsets: Values, plantParameters: ParameterValues,
                                     controllerSchema: ParameterSchema, controllerParameters: ParameterValues,
                                     raised: Set[String], results: Vector[JobResult] = Vector.empty,
                                     adaptation: Boolean = true, excitation: Boolean = true, manualMvs: Set[String] = Set.empty):

  private def mvs = kind.mvs
  private def pvs = kind.pvs
  private def value(v: Values, d: VariableDescriptor) = v.get(d.name).getOrElse(d.initial)

  /** One cycle in AIACE Q3's order: actuators ramp and hold; actuator noise; the plant model over `Ts`; measurement
   *  noise and offsets; the controller on what it was sent.
   *
   *  @return the next simulation and the cycle's record, or why the cycle could not run
   */
  def step: Either[SimulationFailure, (Simulation, Cycle)] =
    val ts     = settings.ts
    val ramped = Values(mvs.map(d => d.name -> ramp(d, ts)).toMap)
    for
      z       <- noise
      delivered = Values(mvs.zipWithIndex.map((d, i) =>
                    d.name -> Simulation.clip(d, value(ramped, d) + settings.actuatorNoise * d.range.span * z(i))).toMap)
      stepped <- plant.step(delivered, ts).left.map(SimulationFailure.Plant(_))
      transmitted = Values(pvs.zipWithIndex.map { (d, i) =>
                      val noisy = stepped.pv.get(d.name).getOrElse(Double.NaN) +
                                  settings.measurementNoise * d.range.span * z(mvs.size + i) + offsets.get(d.name).getOrElse(0.0)
                      d.name -> Simulation.clip(d, noisy)
                    }.toMap)
    yield
      val control  = controller.map(_.step(StepInput(cycle, transmitted, sp, ramped, station, mode, controllerParameters,
                                                     results, adaptation, excitation, manualMvs)))
      val proposed = control.map(_._2.mv).getOrElse(Values.empty)
      val next = station match
        case Station.Auto =>
          Values(mvs.map { d =>
            if manualMvs(d.name) then d.name -> value(manual, d)
            else d.name -> proposed.get(d.name).filter(_.isFinite).map(Simulation.clip(d, _)).getOrElse(value(commanded, d))
          }.toMap)
        case Station.Manual => manual
      val nowRaised = stepped.alarms.collect { case (n, true) => n }.toSet
      val rising    = (nowRaised -- raised).toVector.sorted
        .map(n => Event.of(EventSource.PlantModel, EventKind.Alarm, s"$n raised", ujson.Obj("alarm" -> n)))
      val record = Cycle(cycle, (cycle + 1) * ts, commanded, ramped, delivered, stepped.pv, transmitted, sp, stepped.alarms,
                         control.map(_._2.status), proposed, rising ++ control.map(_._2.events).getOrElse(Vector.empty))
      (copy(plant = stepped.next, controller = control.map(_._1), cycle = cycle + 1, applied = ramped, commanded = next,
            raised = nowRaised, results = control.fold(Vector.empty)(_._2.jobs.map(Job.run))), record)

  /** An actuator one cycle on: towards the commanded value at most `rate x Ts`, inside its range. */
  private def ramp(d: VariableDescriptor, ts: Double): Double =
    val rate  = settings.rates.get(d.name).orElse(d.rate).getOrElse(Double.PositiveInfinity)
    val now   = value(applied, d)
    val limit = rate * ts
    Simulation.clip(d, now + math.max(-limit, math.min(limit, value(commanded, d) - now)))

  /** This cycle's standard normals: MVs first, then PVs, at offset `cycle x count` of the run's stream. */
  private def noise: Either[SimulationFailure, Vector[Double]] =
    val count = mvs.size + pvs.size
    if settings.measurementNoise == 0 && settings.actuatorNoise == 0 then Right(Vector.fill(count)(0.0))
    else
      Simulation.StandardNormal.toRight(SimulationFailure.Noise("no standard normal distribution"))
        .flatMap(n01 => drawSamples(n01, count, settings.seed, cycle * count).left.map(f => SimulationFailure.Noise(f.toString)))

  private def currentPhase: Option[PhaseDescriptor] = phase.flatMap(p => kind.phases.find(_.name == p))

  /** A command applied between cycles, validated against the descriptors (AIACE Q24: the server never trusts the
   *  browser's values).
   *
   *  @param command what to do
   *  @param source  who does it
   *  @return the next simulation and the event that records it, or why it was refused
   */
  def command(command: Command, source: EventSource): Either[CommandFailure, (Simulation, Event)] =
    def event(kind: EventKind, message: String, detail: ujson.Value) = Event.of(source, kind, message, detail)
    def inRange(name: String, v: Double, range: ValueRange) =
      Either.cond(v.isFinite && range.contains(v), v, CommandFailure.OutOfRange(name, v, range))
    command match
      case Command.SetStation(Station.Auto) =>
        if controller.isEmpty then Left(CommandFailure.NoController)
        else currentPhase.filterNot(_.controllerActive) match
          case Some(p) => Left(CommandFailure.PhaseHoldsManual(p.name))
          case None    => Right(copy(station = Station.Auto) -> event(EventKind.Station, "Auto", ujson.Str("Auto")))
      case Command.SetStation(Station.Manual) =>
        // Auto to Manual starts the operator from the actuators' positions: no jump on the operator's side.
        val next = if station == Station.Auto then copy(station = Station.Manual, manual = applied, commanded = applied) else this
        Right(next -> event(EventKind.Station, "Manual", ujson.Str("Manual")))
      case Command.SetMode(m) =>
        Right(copy(mode = m) -> event(EventKind.Mode, m.toString, ujson.Str(m.toString)))
      case Command.SetAdaptation(on) =>
        Right(copy(adaptation = on) -> event(EventKind.Permission, s"adaptation ${Simulation.allowed(on)}", ujson.Obj("adaptation" -> on)))
      case Command.SetExcitation(on) =>
        Right(copy(excitation = on) -> event(EventKind.Permission, s"excitation ${Simulation.allowed(on)}", ujson.Obj("excitation" -> on)))
      case Command.SetSetpoint(n, v) => this.command(Command.SetSetpoints(Map(n -> v)), source)
      case Command.UnlessModel(c) =>
        if controller.exists(_.hasModel) then
          Right(this -> event(EventKind.ScenarioSkipped, s"$c skipped: the controller has a model", ujson.Str(c.toString)))
        else this.command(c, source)
      case Command.SetSetpoints(values) =>
        val cvs     = controller.fold(Vector.empty[CvDescriptor])(_.cvs)
        val refused = values.toVector.flatMap { (n, v) =>
          cvs.find(_.references.contains(n)).toRight(CommandFailure.UnknownVariable(n)).flatMap(cv => inRange(n, v, cv.range)).left.toOption
        }
        // By reference - a band's two limits are two (AIACE F_0162) - in the CVs' order, so that the event reads the same
        // whatever order the batch came in.
        val set = cvs.flatMap(_.references).filter(values.contains).map(n => n -> values(n))
        refused match
          case Vector(one)              => Left(one)
          case more if more.nonEmpty    => Left(CommandFailure.Several(more))
          case _ if values.isEmpty      => Left(CommandFailure.Empty)
          case _ =>
            Right(copy(sp = set.foldLeft(sp)((s, nv) => s.updated(nv._1, nv._2))) ->
                  event(EventKind.Setpoint, set.map((n, v) => s"$n = $v").mkString(", "), ujson.Obj.from(set.map((n, v) => n -> ujson.Num(v)))))
      case Command.SetManualMv(n, v) =>
        for
          d <- mvs.find(_.name == n).toRight(CommandFailure.UnknownVariable(n))
          _ <- inRange(n, v, d.range)
        yield
          val operator = station == Station.Manual || manualMvs(n)
          val next = copy(manual = manual.updated(n, v), commanded = if operator then commanded.updated(n, v) else commanded)
          next -> event(EventKind.Mv, s"$n = $v", ujson.Obj(n -> v))
      case Command.SetMvStation(n, st) =>
        mvs.find(_.name == n).toRight(CommandFailure.UnknownVariable(n)).map { d =>
          val detail = ujson.Obj("mv" -> n, "station" -> st.toString)
          st match
            case Station.Manual =>
              // Into manual from Auto starts the operator from the actuator's position, as global Manual does.
              val start = value(applied, d)
              val bumpless = station == Station.Auto && !manualMvs(n)
              val next =
                if bumpless then copy(manualMvs = manualMvs + n, manual = manual.updated(n, start), commanded = commanded.updated(n, start))
                else copy(manualMvs = manualMvs + n)
              next -> event(EventKind.Station, s"$n Manual", detail)
            case Station.Auto =>
              copy(manualMvs = manualMvs - n) -> event(EventKind.Station, s"$n Auto", detail)
        }
      case Command.EnterPhase(n) =>
        kind.phases.find(_.name == n).toRight(CommandFailure.UnknownPhase(n)).map { p =>
          val forced = !p.controllerActive
          val base   = if forced && station == Station.Auto then applied else manual
          val preset = Values(base.byName ++ p.presets.byName)
          val manualNow = forced || station == Station.Manual
          copy(phase = Some(n), station = if forced then Station.Manual else station, manual = preset,
               commanded = if manualNow then preset else commanded) -> event(EventKind.Phase, n, ujson.Str(n))
        }
      case Command.SetNoise(m, a) =>
        Vector(m, a).find(l => !(l.isFinite && 0 <= l && l <= Simulation.MaxNoise)) match
          case Some(bad) => Left(CommandFailure.InvalidNoise(bad))
          case None => Right(copy(settings = settings.copy(measurementNoise = m, actuatorNoise = a)) ->
                         event(EventKind.Noise, s"measurement $m, actuator $a", ujson.Obj("measurement" -> m, "actuator" -> a)))
      case Command.SetOffset(n, v) =>
        for
          _ <- pvs.find(_.name == n).toRight(CommandFailure.UnknownVariable(n))
          _ <- Either.cond(v.isFinite, v, CommandFailure.OutOfRange(n, v, ValueRange(Double.MinValue, Double.MaxValue)))
        yield copy(offsets = offsets.updated(n, v)) -> event(EventKind.Offset, s"$n + $v", ujson.Obj(n -> v))
      case Command.SetParameter(target, n, v) => parameters(target, Map(n -> v), source)
      case Command.SetParameters(target, vs)  => parameters(target, vs, source)

  /** Parameters set together: each value checked by its spec, then - for the controller - the whole set by the
   *  controller itself, which alone knows its constraints across parameters (AIACE F_0052: Nc above Np had been kept and
   *  silently ignored).
   */
  private def parameters(target: ParameterTarget, values: Map[String, ParameterValue],
                         source: EventSource): Either[CommandFailure, (Simulation, Event)] =
    def event(kind: EventKind, message: String, detail: ujson.Value) = Event.of(source, kind, message, detail)
    val prefix = target match
      case ParameterTarget.Plant      => "plant"
      case ParameterTarget.Controller => "controller"
    val names = values.keys.toVector.sorted
    val data  = ujson.Obj.from(names.map(n => s"$prefix.$n" -> upickle.default.writeJs(values(n))))
    val what  = names.map(n => s"$prefix.$n").mkString(", ")
    target match
      case ParameterTarget.Plant =>
        plant.withParameters(ParameterValues(values)).left.map {
          case PlantModelFailure.Parameters(fs) => CommandFailure.Parameters(fs)
          case PlantModelFailure.Invalid(d)     => CommandFailure.Plant(d)
        }.map(p => copy(plant = p, plantParameters = ParameterValues(plantParameters.byName ++ values)) -> event(EventKind.Parameter, what, data))
      case ParameterTarget.Controller =>
        val each = names.flatMap { n =>
          controllerSchema.specs.find(_.name == n) match
            case None       => Vector(ParameterFailure.Unknown(n))
            case Some(spec) => spec.accept(values(n)).left.toOption.toVector
        }
        val merged = ParameterValues(controllerParameters.byName ++ values)
        for
          _ <- Either.cond(each.isEmpty, (), CommandFailure.Parameters(each))
          _ <- controller.fold(Right(()))(_.check(merged)).left.map(CommandFailure.Parameters(_))
        yield copy(controllerParameters = merged) -> event(EventKind.Parameter, what, data)

  /** The same run with another controller of the same kind: a Reset keeping the identified model (AIACE F_0152).
   *
   *  @param c the controller
   *  @return the run, nothing else changed
   */
  def withController(c: Controller): Simulation = copy(controller = Some(c), results = Vector.empty)

/** Starting a simulation. */
object Simulation:

  /** The highest noise level: sigma half a range already swamps every signal (AIACE Q4). */
  val MaxNoise = 0.5

  private[simulation] val StandardNormal: Option[_Distribution] = _Distribution.of(DistKind.Normal, Vector(0.0, 1.0))

  private def clip(d: VariableDescriptor, v: Double): Double = math.max(d.range.lo, math.min(d.range.hi, v))

  /** A permission as an event says it. */
  private[simulation] def allowed(on: Boolean): String = if on then "allowed" else "not allowed"

  /** A simulation at a cycle of an earlier run, from an imported document (AIACE F_0025, AIACE Q23), every part already
   *  checked by [[Export.restore]]. The actuators head for the document's commanded MVs (AIACE F_0089: in Auto the
   *  controller's last proposal, which they were still ramping towards); a document without them resumes as before -
   *  in Manual towards the operator's MVs, in Auto holding until the controller's next proposal. The applied MVs are
   *  the controller's previous move (AIACE Q19).
   *
   *  @param commanded what the actuators ramp towards next cycle, if the document says
   *  @param raised    the alarms raised at the export's last cycle, so their rise is not reported again (AIACE F_0093)
   *  @param adaptation whether adaptation was allowed (AIACE F_0163)
   *  @param excitation whether excitation was allowed (AIACE F_0163)
   *  @param manualMvs  the MVs in manual (AIACE F_0032)
   */
  private[simulation] def resume(kind: PlantModelKind, plant: PlantModel, controller: Option[Controller],
                                 controllerId: Option[String], settings: Settings, cycle: Long, phase: Option[String],
                                 station: Station, mode: Mode, applied: Values, manual: Values, sp: Values,
                                 offsets: Values, plantParameters: ParameterValues, controllerSchema: ParameterSchema,
                                 controllerParameters: ParameterValues, commanded: Option[Values] = None,
                                 raised: Set[String] = Set.empty, adaptation: Boolean = true,
                                 excitation: Boolean = true, manualMvs: Set[String] = Set.empty): Simulation =
    // A document's commanded MVs (AIACE F_0089); without them, what the station would command at rest.
    val target = commanded.getOrElse(if station == Station.Manual then manual else applied)
    Simulation(kind, plant, controller, controllerId, settings, cycle, phase, station, mode, applied, target, manual,
               sp, offsets, plantParameters, controllerSchema, controllerParameters, raised, Vector.empty, adaptation, excitation,
               manualMvs)

  /** The event recording a refused command: a run goes on after one (a live action may have changed what
   *  a scenario assumed).
   *
   *  @param command the command
   *  @param failure why it was refused
   *  @param source  who gave it
   */
  def refused(command: Command, failure: CommandFailure, source: EventSource): Event =
    Event.of(source, EventKind.Refused, s"$command refused: $failure", ujson.Str(failure.toString))

  /** A run at its start: the actuators at the MVs' initial values, the station in Manual, the plant model in
   *  its first phase (whose presets the operator's MVs take), no setpoint until one is set.
   *
   *  @param kind                 the plant model's kind
   *  @param plant                the plant model, as instantiated or restored
   *  @param controller           the controller, if one is bound
   *  @param settings             the settings
   *  @param plantParameters      the parameters the plant model was made with, completed with the defaults
   *  @param controllerSchema     the controller kind's parameters
   *  @param controllerParameters the controller's parameters
   *  @param controllerId         the controller kind's id
   *  @return the simulation, or why the settings are refused
   */
  def start(kind: PlantModelKind, plant: PlantModel, controller: Option[Controller], settings: Settings,
            plantParameters: ParameterValues = ParameterValues.empty,
            controllerSchema: ParameterSchema = ParameterSchema.empty,
            controllerParameters: ParameterValues = ParameterValues.empty,
            controllerId: Option[String] = None): Either[SimulationFailure, Simulation] =
    val bad = Vector(
      Option.when(!(settings.ts.isFinite && Settings.TsRange.contains(settings.ts)))(
        s"Ts ${settings.ts}: outside [${Settings.TsRange.lo}, ${Settings.TsRange.hi}] s"),
      Vector(settings.measurementNoise, settings.actuatorNoise).find(l => !(l.isFinite && 0 <= l && l <= MaxNoise))
        .map(l => s"noise level $l: outside [0, $MaxNoise]")
    ).flatten ++ settings.rates.toVector.sortBy(_._1).collect {
      case (n, _) if !kind.mvs.exists(_.name == n) => s"rate for $n: no such MV"
      case (n, r) if !(r.isFinite && Settings.RateRange.contains(r)) =>
        s"rate for $n: $r outside [${Settings.RateRange.lo}, ${Settings.RateRange.hi}]"
    }
    val plantValues = kind.parameters.validate(plantParameters)
    if bad.nonEmpty then Left(SimulationFailure.Invalid(bad.mkString("; ")))
    else if plantValues.isLeft then Left(SimulationFailure.Invalid(s"plant model parameters: ${plantValues.left.toOption.toVector.flatten.mkString(", ")}"))
    else
      val initial = Values(kind.mvs.map(d => d.name -> d.initial).toMap)
      val first   = kind.phases.headOption
      val manual  = Values(initial.byName ++ first.map(_.presets.byName).getOrElse(Map.empty))
      Right(Simulation(kind, plant, controller, controllerId, settings, 0L, first.map(_.name), Station.Manual, Mode.Control, initial,
                       manual, manual, Values.empty, Values.empty, plantValues.getOrElse(plantParameters), controllerSchema,
                       controllerParameters, Set.empty))
