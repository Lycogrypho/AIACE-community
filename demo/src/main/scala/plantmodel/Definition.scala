package it.grypho.scala.aiace
package plantmodel

import upickle.default.ReadWriter
import upickle.implicits.allowUnknownKeys

// The JSON document of an equation-defined plant model, as written (AIACE DesignNotes Q20). Read with every
// unknown key refused: a misspelt field (`derivate`) would otherwise be dropped silently and the model run
// without it. The loader (EquationKind.load) checks what these hold; they check nothing themselves.

/** A real parameter of the model.
 *
 *  @param name        its name in the equations
 *  @param unit        its unit, empty when dimensionless
 *  @param default     its value when none is given
 *  @param min         the lowest admissible value
 *  @param max         the highest admissible value
 *  @param description one line for the UI
 */
@allowUnknownKeys(false)
final case class ParameterDef(name: String, unit: String = "", default: Double, min: Double, max: Double,
                              description: String = "") derives ReadWriter

/** A manipulated variable.
 *
 *  @param name    its name in the equations and to the controller
 *  @param unit    its unit
 *  @param range   `[lo, hi]`
 *  @param initial its value at the start of a run
 *  @param rate    its rate limit in units per second, applied by the simulation (AIACE Q20)
 *  @param deadBand  its dead-band in units, given to the controller (AIACE F_0164); 0 for none
 *  @param learnBand `[lo, hi]`, where Learn may move it (AIACE F_0164); its range when absent
 */
@allowUnknownKeys(false)
final case class MvDef(name: String, unit: String = "", range: (Double, Double), initial: Double, rate: Double,
                       deadBand: Double = 0.0, learnBand: Option[(Double, Double)] = None)
  derives ReadWriter

/** A state, integrated from its derivative.
 *
 *  @param name       its name in the equations
 *  @param unit       its unit
 *  @param initial    its value at the start of a run
 *  @param derivative its time derivative, per second, as a Leonardo expression
 */
@allowUnknownKeys(false)
final case class StateDef(name: String, unit: String = "", initial: Double, derivative: String) derives ReadWriter

/** An algebraic unknown, solved at every evaluation so that its residual is zero (AIACE F_0037): a quantity the
 *  equations fix implicitly, such as a node's pressure where the flows in and out balance.
 *
 *  @param name     its name in the equations
 *  @param unit     its unit
 *  @param initial  the first guess of the solve at the start of a run
 *  @param residual a Leonardo expression meaning `residual = 0`; it may use every unknown and every algebra entry
 */
@allowUnknownKeys(false)
final case class UnknownDef(name: String, unit: String = "", initial: Double, residual: String) derives ReadWriter

/** A named intermediate quantity; it may use the entries above it, never those below.
 *
 *  @param name its name in the equations
 *  @param expr its value, as a Leonardo expression
 */
@allowUnknownKeys(false)
final case class AlgebraDef(name: String, expr: String) derives ReadWriter

/** A process variable, published to the controller.
 *
 *  @param name  its name to the controller
 *  @param unit  its unit
 *  @param range `[lo, hi]`, the scale of its noise
 *  @param expr  its value, as a Leonardo expression
 */
@allowUnknownKeys(false)
final case class PvDef(name: String, unit: String = "", range: (Double, Double), expr: String) derives ReadWriter

/** What a raised alarm does to a parameter, for the rest of the run.
 *
 *  @param parameter the parameter
 *  @param value     its new value
 */
@allowUnknownKeys(false)
final case class EffectDef(parameter: String, value: Double) derives ReadWriter

/** An alarm.
 *
 *  @param name      its name
 *  @param condition one comparison, as a Leonardo expression: `P1p - P2p > dP_break`
 *  @param latch     whether it stays raised once raised, until the run is reset
 *  @param effects   what raising it does
 */
@allowUnknownKeys(false)
final case class AlarmDef(name: String, condition: String, latch: Boolean = true, effects: Vector[EffectDef] = Vector.empty)
  derives ReadWriter

/** A phase of operation, moved through by the user (AIACE O37).
 *
 *  @param name       its name
 *  @param mv         the MVs it presets on entry
 *  @param controller `false` when it holds the station in Manual
 */
@allowUnknownKeys(false)
final case class PhaseDef(name: String, mv: Map[String, Double] = Map.empty, controller: Boolean) derives ReadWriter

/** How the states are integrated over one cycle.
 *
 *  @param method   `RK4`, the one method this version runs
 *  @param substeps steps per cycle, at least
 *  @param maxStep  the longest step, in seconds, if any (F_0019): a longer cycle takes more steps, as RK4 holds stable
 *                  only while a step is within about 2.8 times the fastest time constant
 */
@allowUnknownKeys(false)
final case class IntegrationDef(method: String, substeps: Int, maxStep: Option[Double] = None) derives ReadWriter

/** A whole plant model document.
 *
 *  @param format      the document format, 1
 *  @param id          a stable identifier, e.g. `uf-test`
 *  @param name        the name shown in the UI
 *  @param diagram     the P&ID image shipped beside the document (AIACE Q26), if any
 *  @param parameters  the parameters
 *  @param mvs         the manipulated variables
 *  @param states      the states
 *  @param unknowns    the algebraic unknowns, one residual each
 *  @param algebra     the intermediate quantities, in dependency order
 *  @param pvs         the process variables
 *  @param alarms      the alarms
 *  @param phases      the phases, in order
 *  @param integration the integration
 */
@allowUnknownKeys(false)
final case class Definition(format: Int, id: String, name: String, diagram: Option[String] = None,
                            parameters: Vector[ParameterDef] = Vector.empty, mvs: Vector[MvDef],
                            states: Vector[StateDef] = Vector.empty, unknowns: Vector[UnknownDef] = Vector.empty,
                            algebra: Vector[AlgebraDef] = Vector.empty,
                            pvs: Vector[PvDef], alarms: Vector[AlarmDef] = Vector.empty,
                            phases: Vector[PhaseDef] = Vector.empty, integration: IntegrationDef) derives ReadWriter
