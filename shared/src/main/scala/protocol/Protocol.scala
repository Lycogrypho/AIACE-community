package it.grypho.scala.aiace
package protocol

import contract.*
import upickle.default.ReadWriter

/** How fast the browser asks a run to go (AIACE Q3); pausing is a command of its own. */
enum SpeedSetting derives ReadWriter:
  /** `cycles` per wall-clock second. */
  case PerSecond(cycles: Double)
  /** As fast as the cycles compute. */
  case Unthrottled

/** What a Reset carries from the run it replaces into the new one (AIACE F_0151). */
enum Keep derives ReadWriter:
  /** The CVs' setpoints and limits. */
  case Setpoints
  /** The operator's MVs. */
  case ManualMvs
  /** The controller's parameters, when the controller kind is the same. */
  case ControllerParameters
  /** The plant model's parameters, when the plant model is the same. */
  case PlantParameters
  /** The controller's identified model, when the controller kind and Ts are the same (AIACE F_0152). */
  case Model

/** One command from the browser, posted to `/api/command` (AIACE Q24, AIACE O9). The server validates every one against
 *  the descriptors and answers 400 with the reason when it refuses. */
enum ClientCommand derives ReadWriter:
  /** Run at a speed. */
  case Run(speed: SpeedSetting)
  /** Pause between cycles. */
  case Pause
  /** Run one cycle. */
  case Step
  /** A new run of a plant model, with a controller kind or none: kinds bind at reset (AIACE Q24); what it keeps of the
   *  run it replaces, each value applied to the new run as a command and refused there if it no longer fits (AIACE F_0151). */
  case Reset(plantModel: String, ts: Double, seed: Long, controller: Option[String], keep: Set[Keep] = Set.empty)
  /** Auto or Manual. */
  case SetStation(station: Station)
  /** Off, Learn, Control or Hybrid. */
  case SetMode(mode: Mode)
  /** Allow the controller to change its model or tuning by itself, or withhold it (AIACE F_0163). */
  case SetAdaptation(allowed: Boolean)
  /** Allow the controller to excite the MVs, or withhold it (AIACE F_0163). */
  case SetExcitation(allowed: Boolean)
  /** A CV's setpoint or limit. */
  case SetSetpoint(name: String, value: Double)
  /** Several setpoints or limits, applied together on one cycle, all or none (AIACE F_0150). */
  case SetSetpoints(values: Map[String, Double])
  /** The operator's value of an MV. */
  case SetManualMv(name: String, value: Double)
  /** One MV's station (AIACE F_0032): in manual it takes the operator's value while the others follow the controller. */
  case SetMvStation(name: String, station: Station)
  /** Move to a phase. */
  case EnterPhase(name: String)
  /** The noise levels, as fractions of the ranges. */
  case SetNoise(measurement: Double, actuator: Double)
  /** A link offset on a PV. */
  case SetOffset(name: String, value: Double)
  /** A parameter of the `plant` model or of the `controller`. */
  case SetParameter(target: String, name: String, value: ParameterValue)
  /** Record the run into the database, from the next cycle, or stop (AIACE Q22: a toggle). */
  case SetRecording(on: Boolean)
  /** Play a shipped scenario from the next cycle (AIACE Q21); live commands stay possible. */
  case PlayScenario(id: String)
  /** Play a scenario of the operator's library from the next cycle (AIACE F_0153). */
  case PlayLibraryScenario(name: String)
  /** Delete a scenario from the operator's library (AIACE F_0153); the page asks for confirmation first. */
  case DeleteLibraryScenario(name: String)
  /** Autotune the controller on its identified model, in the background (AIACE Q18, AIACE F_0028). */
  case Autotune
  /** Stop the autotuning under way; the tuning in force is kept (AIACE F_0135). */
  case StopAutotune

/** One cycle as the browser receives it: the server's cycle record, field for field.
 *
 *  @param cycle       the cycle number
 *  @param time        the plant time at its end, in seconds
 *  @param commanded   the MVs the actuators headed for
 *  @param applied     the actuator positions
 *  @param delivered   what the plant model received, actuator noise included
 *  @param pv          the PVs, true values
 *  @param transmitted the PVs as transmitted
 *  @param sp          the setpoints
 *  @param alarms      the alarms
 *  @param status      the controller's status
 *  @param proposed    the controller's MVs
 *  @param events      what happened in the cycle
 */
final case class CycleSample(cycle: Long, time: Double, commanded: Values, applied: Values, delivered: Values, pv: Values,
                             transmitted: Values, sp: Values, alarms: Map[String, Boolean],
                             status: Option[ControllerStatus], proposed: Values, events: Vector[Event]) derives ReadWriter

/** One server-sent event on `/api/stream`, at most one per redraw tick (AIACE Q24).
 *
 *  @param cycles   the cycles since the last message, the latest ones if there were more than a tick carries
 *  @param events   the commands applied or refused since the last message
 *  @param running  whether the run is going
 *  @param speed    its speed when running
 *  @param overruns cycles that took longer than the period, since the run's start
 *  @param skipped  cycles run since the last message but not carried in it (the database has them all)
 *  @param failure  why the run stopped, if a step was refused
 *  @param epoch    the run the message belongs to, as [[RunState.epoch]] (F_0020)
 */
final case class StreamMessage(cycles: Vector[CycleSample], events: Vector[Event], running: Boolean,
                               speed: Option[SpeedSetting], overruns: Long, skipped: Long, failure: Option[String],
                               epoch: Long = 0L)
  derives ReadWriter

/** Everything the page needs to draw itself, from `/api/state` (AIACE Q24: also after a reload).
 *
 *  @param plantModel       the plant model's id
 *  @param plantModelName   its display name
 *  @param diagram          its P&ID image, served at `/api/diagram`
 *  @param mvs              its MVs
 *  @param pvs              its PVs
 *  @param cvs              the controller's CVs, empty without a controller
 *  @param phases           its phases
 *  @param plantSchema      its parameters
 *  @param plantParameters  their values in force
 *  @param controller       the controller kind's id, if one is bound
 *  @param cycle            the next cycle
 *  @param phase            the phase
 *  @param station          Auto or Manual
 *  @param mode             the mode
 *  @param running          whether the run is going
 *  @param speed            its speed when running
 *  @param ts               the sample time, in seconds
 *  @param seed             the run's seed
 *  @param measurementNoise the measurement noise level
 *  @param actuatorNoise    the actuator noise level
 *  @param sp               the setpoints
 *  @param manual           the operator's MVs
 *  @param applied          the actuator positions
 *  @param overruns         cycles that took longer than the period
 *  @param recording        whether the run is being recorded
 *  @param recordedRun      the database id of the run being or last recorded, for its CSV at `/api/csv?run=`
 *  @param database         the engine and file the server records into, if it has a database
 *  @param controllerKinds  the controller kinds a reset may bind, in the kinds' order (AIACE F_0201)
 *  @param controllerSchema the bound controller's parameters, empty without one
 *  @param controllerParameters their values in force
 *  @param scenarios        the shipped scenarios a run may play
 *  @param adaptation       whether the controller may change its model or tuning by itself (AIACE F_0163)
 *  @param excitation       whether the controller may excite the MVs (AIACE F_0163)
 *  @param manualMvs        the MVs in manual, sorted (AIACE F_0032)
 *  @param library          the operator's library of scenarios, by name, each checked against the run (AIACE F_0153)
 *  @param plantModels      the plant models a reset may run, in the providers' order (AIACE F_0201)
 *  @param epoch            the run: larger for each run that replaces another - a Reset, an import, a restarted server -
 *                          so the page starts its chart again on a new run and drops what still arrives of an old one
 *                          (F_0020); a run's cycle cannot tell, since an import starts at any cycle
 */
final case class RunState(plantModel: String, plantModelName: String, diagram: Option[String],
                          mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor], cvs: Vector[CvDescriptor],
                          phases: Vector[PhaseDescriptor], plantSchema: ParameterSchema, plantParameters: ParameterValues,
                          controller: Option[String], cycle: Long, phase: Option[String], station: Station, mode: Mode,
                          running: Boolean, speed: Option[SpeedSetting], ts: Double, seed: Long, measurementNoise: Double,
                          actuatorNoise: Double, sp: Values, manual: Values, applied: Values, overruns: Long,
                          recording: Boolean, recordedRun: Option[Long], database: Option[String],
                          controllerKinds: Vector[KindChoice], controllerSchema: ParameterSchema,
                          controllerParameters: ParameterValues, scenarios: Vector[String], adaptation: Boolean = true,
                          excitation: Boolean = true, manualMvs: Vector[String] = Vector.empty,
                          library: Vector[LibraryScenario] = Vector.empty,
                          plantModels: Vector[String] = Vector.empty, epoch: Long = 0L) derives ReadWriter:
  /** Whether an MV takes the operator's value: every MV in Manual, those in manual in Auto (AIACE F_0032).
   *
   *  @param mv the MV's name
   */
  def operates(mv: String): Boolean = station == Station.Manual || manualMvs.contains(mv)

/** A controller kind a reset may bind, as the page's selector lists it (AIACE F_0201): the page names no kind of its own.
 *
 *  @param id    the kind's id
 *  @param label its short name
 */
final case class KindChoice(id: String, label: String) derives ReadWriter

/** A scenario of the operator's library, as the page lists it under Play (AIACE F_0153).
 *
 *  @param name    its name, kept apart from the shipped scenarios' ids
 *  @param refused why it cannot play on the run in force, if it cannot: the page lists it greyed
 */
final case class LibraryScenario(name: String, refused: Option[String]) derives ReadWriter

/** A recorded run, as the Compare drawer lists it from `/api/runs` (AIACE F_0034).
 *
 *  @param id         its database id
 *  @param startedAt  when it started, ISO-8601 UTC
 *  @param plantModel its plant model's id
 *  @param controller the controller kind's id, if one was bound
 *  @param cycles     the cycles it recorded
 *  @param scenario   the first scenario it played, if any
 */
final case class RecordedRun(id: Long, startedAt: String, plantModel: String, controller: Option[String], cycles: Long,
                             scenario: Option[String]) derives ReadWriter

/** One variable of a [[RunSeries]].
 *
 *  @param column the CSV's header for it: its name, `<cv>_sp` for a setpoint
 *  @param name   the variable's name
 *  @param kind   MV, PV or SP
 *  @param unit   its unit
 *  @param range  its physical range
 *  @param values its true value at each of the series' cycles; none where the cycle recorded none
 */
final case class SeriesColumn(column: String, name: String, kind: String, unit: String, range: ValueRange,
                              values: Vector[Option[Double]]) derives ReadWriter

/** Chosen variables of a recorded run, from `/api/runs/<id>/series` (AIACE F_0034): one cycle in `every` kept, so the
 *  series holds at most `/api/runs`' point bound.
 *
 *  @param run     the run's database id
 *  @param every   one cycle kept in so many
 *  @param cycles  the cycles kept, counted from the run's first
 *  @param columns the variables asked for, in the order asked
 */
final case class RunSeries(run: Long, every: Long, cycles: Vector[Long], columns: Vector[SeriesColumn]) derives ReadWriter
