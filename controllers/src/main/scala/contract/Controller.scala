package it.grypho.scala.aiace
package contract

/** A kind of controller (AIACE Q8): what it needs, and how to make one.
 *
 *  A kind binds to a plant model through its descriptors only, never its equations (AIACE O4), and refuses a
 *  plant model it cannot drive rather than controlling it badly.
 */
trait ControllerKind:

  /** A stable identifier, as the JSON export records it, e.g. `pid`. */
  def id: String

  /** The name shown in the UI. */
  def name: String

  /** The kind's parameters: the UI's form, and what `bind` validates. */
  def parameters: ParameterSchema

  /** The kind's version, as a configuration names it (`kindVersion`): raised when its parameters change
   *  incompatibly (AIACE F_0165). */
  def version: Int = 1

  /** The CV roles it accepts (AIACE F_0165): every one unless the kind says otherwise. */
  def cvKinds: Vector[CvKind] = CvKind.values.toVector

  /** A controller for a plant model with these variables.
   *
   *  @param mvs    the MVs it would drive
   *  @param pvs    the PVs it would read
   *  @param config its parameter values, partial ones completed with the defaults
   *  @return the controller, or why this kind cannot drive these variables
   */
  def bind(mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
           config: ParameterValues): Either[BindFailure, Controller]

  /** A controller from a snapshot taken by this kind (AIACE Q23).
   *
   *  @param snapshot what [[Controller.snapshot]] returned; its format is the kind's own
   *  @param mvs      the MVs, as for `bind`
   *  @param pvs      the PVs, as for `bind`
   *  @param config   its parameter values
   *  @return the controller, or why the snapshot is refused
   */
  def restore(snapshot: ujson.Value, mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
              config: ParameterValues): Either[RestoreFailure, Controller]

/** A controller: an immutable value whose `step` returns the next controller, so a
 *  snapshot, a restore, a replay or a test needs no hidden state.
 */
trait Controller:

  /** The CVs it controls, as combinations of PVs. */
  def cvs: Vector[CvDescriptor]

  /** Its current mode. */
  def mode: Mode

  /** One cycle.
   *
   *  @param in the cycle's PVs, setpoints, the MVs actually applied, station, mode and parameters
   *  @return the next controller, and what it proposes and reports
   */
  def step(in: StepInput): (Controller, StepOutput)

  /** Everything `step` needs next time - model, tuning, history - in the kind's own versioned format. */
  def snapshot: ujson.Value

  /** Whether it holds a model of the process: a scenario's `unless: model` events are skipped then (AIACE F_0152). A
   *  controller that learns no model never has one. */
  def hasModel: Boolean = false

  /** Whether a whole set of parameter values is one this controller can run with - its constraints across
   *  parameters, beyond each value's own range, which the schema checks (AIACE F_0052). The loop refuses a command that
   *  would leave the set invalid.
   *
   *  @param values the full set, as it would be after the command
   *  @return nothing, or every reason it cannot
   */
  def check(values: ParameterValues): Either[Vector[ParameterFailure], Unit] = Right(())

  /** The same controller under new ranges (AIACE F_0164): the PLC may change an output's or a CV's range while it runs. The
   *  model is kept, what derives from the ranges is rebuilt, and the model's quality is re-expressed in the new ranges.
   *  A kind that cannot refuses.
   *
   *  @param mvs each MV's new range, by name; an MV not named keeps its own
   *  @param cvs each CV's new range, by name; a CV not named keeps its own
   *  @return the controller, or why the ranges are refused
   */
  def withRanges(mvs: Map[String, ValueRange], cvs: Map[String, ValueRange]): Either[String, Controller] =
    Left("this controller kind cannot change its ranges")

/** What a controller receives each cycle.
 *
 *  @param cycle      the cycle number
 *  @param pv         the PVs as transmitted (noise included)
 *  @param sp         the setpoints and limits
 *  @param applied    the MVs the plant model actually received - the operator's in Manual - so the
 *                    controller's previous move is always the real one: bumpless by construction (AIACE Q12)
 *  @param station    Auto or Manual
 *  @param mode       the mode asked for
 *  @param parameters the controller's parameters, live: they may change between cycles
 *  @param results    the jobs finished since the last cycle, those of earlier outputs (AIACE F_0161)
 *  @param adaptation whether the controller may change its model or tuning by itself - Hybrid's updates, a
 *                    self-started autotuning - in any mode (AIACE F_0163); asked-for work and Learn run regardless
 *  @param excitation whether the controller may excite the MVs - Learn's and re-learning's experiments, a dither
 *                    (AIACE F_0163); without it they wait
 *  @param manual     the MVs the operator holds while the station is Auto (AIACE F_0032): the loop applies the operator's
 *                    value for them, so the controller treats each as a measured input it cannot move; in Manual
 *                    every MV is the operator's whatever this says
 */
final case class StepInput(cycle: Long, pv: Values, sp: Values, applied: Values, station: Station, mode: Mode,
                           parameters: ParameterValues, results: Vector[JobResult] = Vector.empty,
                           adaptation: Boolean = true, excitation: Boolean = true, manual: Set[String] = Set.empty):
  /** Whether an MV is the operator's this cycle: every MV in Manual, those in `manual` in Auto (AIACE F_0032).
   *
   *  @param mv the MV's name
   */
  def held(mv: String): Boolean = station == Station.Manual || manual.contains(mv)

  /** The MVs the operator holds in Auto, in the order given: what Learn and Hybrid refuse with, and the status names.
   *
   *  @param mvs the controller's MVs, in its order
   */
  def heldInAuto(mvs: Vector[String]): Vector[String] = if station == Station.Auto then mvs.filter(manual.contains) else Vector.empty

/** What a supervisory controller sends to the controller it drives (AIACE Q11.6): nothing builds one yet;
 *  the field exists so that the first supervisor needs no contract change.
 *
 *  @param sp         setpoints for the child
 *  @param parameters parameters for the child
 */
final case class ChildCommand(sp: Values, parameters: ParameterValues)

/** What a controller returns each cycle.
 *
 *  @param mv     the MVs it proposes; the loop ignores them in Manual
 *  @param status what it is doing, for the UI
 *  @param events what happened this cycle: fallbacks, model updates, refusals
 *  @param child  commands for a driven controller, if it supervises one
 *  @param jobs   heavy work for the runtime to run off the cycle; their results come back in a later input (AIACE F_0161)
 */
final case class StepOutput(mv: Values, status: ControllerStatus, events: Vector[Event], child: Option[ChildCommand],
                            jobs: Vector[Job] = Vector.empty)

/** Heavy work a step hands back instead of doing it inside the cycle (AIACE F_0161, AIACE DesignNotes 13.5): an identification, a
 *  fit, an autotuning. A pure function of data the controller captured when it made the job, so it can run on any
 *  thread while the controller keeps stepping; the controller stays an immutable value.
 */
trait Job:
  /** The ticket, unique within the controller that made it: its result carries it back. */
  def id: Long
  /** Which lane of the runtime's queue it waits in. */
  def lane: JobLane
  /** The work. It may throw; [[Job.run]] turns that into a result. */
  def run(): JobOutcome

/** Running jobs. */
object Job:

  /** Runs a job, never throwing: what it throws (but a fatal error) becomes a refused result.
   *
   *  @param job the job
   *  @return its result, for a later input
   */
  def run(job: Job): JobResult =
    try JobResult(job.id, Right(job.run()))
    catch case scala.util.control.NonFatal(e) => JobResult(job.id, Left(s"job ${job.id} failed: $e"))

/** What a job computed: each controller kind defines its own, and reads only its own back. */
trait JobOutcome

/** A finished job, as a later input carries it.
 *
 *  @param id      the job's ticket
 *  @param outcome what it computed, or why it failed
 */
final case class JobResult(id: Long, outcome: Either[String, JobOutcome])

/** The lanes of the runtime's queue (AIACE decision E3): fits first; autotuning, minutes long, one at a time. */
enum JobLane:
  /** Identifications and fits: seconds, run first. */
  case Fit
  /** Autotuning: minutes, one at a time. */
  case Autotune

/** Why a controller kind cannot drive a plant model. */
enum BindFailure:
  /** A variable the kind needs is not offered. */
  case MissingVariable(name: String, kind: VariableKind)
  /** The parameters were refused. */
  case Parameters(failures: Vector[ParameterFailure])
  /** Anything else the kind cannot handle, said in one line. */
  case Unsupported(detail: String)

/** Why a snapshot was refused (AIACE Q23). */
enum RestoreFailure:
  /** The snapshot's format is not one this version reads. */
  case UnknownFormat(found: String)
  /** The snapshot is malformed. */
  case Invalid(detail: String)
  /** The parameters were refused. */
  case Parameters(failures: Vector[ParameterFailure])
