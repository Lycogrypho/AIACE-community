package it.grypho.scala.aiace
package plantmodel

import contract.{ParameterFailure, ParameterSchema, ParameterValues, PhaseDescriptor, RestoreFailure, Values, VariableDescriptor}

/** A kind of plant model: its variables, parameters and phases, and how to make one (AIACE Q19, AIACE Q20).
 *
 *  The equation-defined kind of AIACE F_0019 is the first; `uf-test` is one of its documents.
 */
trait PlantModelKind:

  /** A stable identifier, as the JSON export records it, e.g. `uf-test`. */
  def id: String

  /** The name shown in the UI. */
  def name: String

  /** The plant model's parameters. */
  def parameters: ParameterSchema

  /** The MVs it reads. */
  def mvs: Vector[VariableDescriptor]

  /** The PVs it publishes. */
  def pvs: Vector[VariableDescriptor]

  /** Its phases of operation, in order; empty when it has none. */
  def phases: Vector[PhaseDescriptor]

  /** The name of its P&ID image, shown beside it in the UI (AIACE Q26), if it has one. */
  def diagram: Option[String]

  /** A plant model at its initial state.
   *
   *  @param config its parameter values, partial ones completed with the defaults
   *  @return the plant model, or why it cannot be made
   */
  def instantiate(config: ParameterValues): Either[PlantModelFailure, PlantModel]

  /** A plant model from a snapshot taken by this kind (AIACE Q23).
   *
   *  @param snapshot what [[PlantModel.snapshot]] returned
   *  @param config   its parameter values
   *  @return the plant model, or why the snapshot is refused
   */
  def restore(snapshot: ujson.Value, config: ParameterValues): Either[RestoreFailure, PlantModel]

/** A plant model: an immutable value whose `step` returns the next one. It is always ideal - noise
 *  belongs to the link (AIACE Q4). */
trait PlantModel:

  /** Integrates over one cycle with the MVs held (zero-order hold, AIACE Q3).
   *
   *  @param applied the MVs the actuators deliver, after their rate limits
   *  @param dt      the cycle's plant time in seconds, `Ts`
   *  @return the next plant model with its PVs and alarms, or why the step was refused
   */
  def step(applied: Values, dt: Double): Either[StepFailure, PlantStep]

  /** The same plant model with some parameters changed, for the steps that follow (AIACE F_0021: a scenario's
   *  `parameter` event, or the user's change during a run).
   *
   *  @param values the parameters to change, by name; the others keep their values
   *  @return the plant model, or every parameter refused by the kind's schema
   */
  def withParameters(values: ParameterValues): Either[PlantModelFailure, PlantModel]

  /** Its internal state, in the kind's own versioned format. */
  def snapshot: ujson.Value

/** The result of one plant model step.
 *
 *  @param next   the plant model after the step
 *  @param pv     its PVs, true values (the link adds the noise)
 *  @param alarms each alarm by name, `true` while raised (a latched one stays raised)
 */
final case class PlantStep(next: PlantModel, pv: Values, alarms: Map[String, Boolean])

/** Why a plant model cannot be made. */
enum PlantModelFailure:
  /** The parameters were refused. */
  case Parameters(failures: Vector[ParameterFailure])
  /** Anything else, said in one line. */
  case Invalid(detail: String)

/** Why a plant model step was refused (AIACE Q30: a step that leaves the finite numbers is a refusal, not a
 *  value). */
enum StepFailure:
  /** The time step is not a positive finite number. */
  case InvalidTimeStep(dt: Double)
  /** An MV the plant model reads was not given. */
  case MissingInput(name: String)
  /** A variable left the finite numbers. */
  case NotFinite(variable: String)
  /** The algebraic unknowns have no certified root (AIACE F_0037); `detail` names them and says why. */
  case NotSolved(detail: String)
