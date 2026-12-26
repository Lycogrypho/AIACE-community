package it.grypho.scala.aiace
package app

import contract.*
import controller.tune.{ScriptPoint, TuningScript}
import simulation.{Command, Scenario, Simulation}

/** Autotuning's test case as the application ships it (AIACE Q18, AIACE Q43): the scenario `tuning-test`, converted into the
 *  controller's [[controller.tune.TuningScript]] - a scenario belongs to the server, which a controller cannot reach.
 */
object Tuning:

  /** The shipped scenario autotuning plays. */
  val ScenarioId = "tuning-test"

  /** A scenario as a test case: its setpoints, and its offsets on PVs carried to every CV that combines them; it
   *  must stop, and may hold nothing else.
   *
   *  @param scenario the scenario
   *  @param cvs      the controller's CVs
   *  @return the test case, or why the scenario is not one
   */
  def script(scenario: Scenario, cvs: Vector[CvDescriptor]): Either[String, TuningScript] =
    val others = scenario.events.filter {
      case (_, _: Command.SetSetpoint) | (_, _: Command.SetOffset) => false
      case _                                                       => true
    }.map((at, c) => s"$c at $at")
    for
      stop <- scenario.stopAt.filter(_ > 0).toRight(s"scenario '${scenario.name}' does not stop: a test case has a length")
      _    <- Either.cond(others.isEmpty, (), s"a test case holds setpoints and offsets only, not ${others.mkString(", ")}")
    yield
      val setpoints = scenario.events.collect { case (at, Command.SetSetpoint(n, v)) => ScriptPoint(at.toInt, n, v) }
      // A PV offset is a level: each change sets the offset of every CV combining that PV to its weighted sum.
      val (_, offsets) = scenario.events.foldLeft((Map.empty[String, Double], Vector.empty[ScriptPoint])) {
        case ((levels, acc), (at, Command.SetOffset(pv, v))) =>
          val now = levels.updated(pv, v)
          val touched = cvs.filter(_.terms.contains(pv))
          (now, acc ++ touched.map(cv => ScriptPoint(at.toInt, cv.name, cv.terms.map((n, k) => k * now.getOrElse(n, 0.0)).sum)))
        case (state, _) => state
      }
      TuningScript(stop.toInt, setpoints, offsets)

  /** The shipped test case, checked against a simulation's plant model and controller.
   *
   *  @param sim the simulation whose controller is tuned
   */
  def shipped(sim: Simulation): Either[String, TuningScript] =
    Scenarios.load(ScenarioId, sim).left.map(_.mkString("; ")).flatMap(script(_, sim.controller.toVector.flatMap(_.cvs)))
