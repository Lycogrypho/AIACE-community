package it.grypho.scala.aiace
package runtime

/** One variable at one cycle, as every AIACE store records cycles (AIACE Q22's long format): the demo's recordings and a
 *  deployment's history (AIACE F_0171) - one row type, decoupled from what produced the cycle.
 *
 *  @param cycle       the cycle
 *  @param time        when it ended, seconds: the plant time in the demo, the wall clock (epoch) in a deployment
 *  @param name        the variable
 *  @param value       its value: in the demo an MV's position, a PV's true value, a setpoint; in a deployment what the
 *                     controller was given or proposed
 *  @param transmitted its value through the demo's link: what the plant model received, what the controller
 *                     received; none in a deployment, where nothing is simulated
 *  @param kind        what the value is - `MV`, `PV`, `SP` in the demo, and a deployment's own kinds: a CV's setpoint may
 *                     share its PV's name (FT2), so the name alone is not a key (AIACE F_0066)
 */
final case class SampleRow(cycle: Long, time: Double, name: String, value: Double, transmitted: Option[Double], kind: String)
