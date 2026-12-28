package it.grypho.scala.aiace

/** The simulation loop: a [[simulation.Simulation]] is an immutable value
 *  whose `step` runs one cycle - actuators, plant model, link noise, controller - and returns the next one
 *  with the cycle's record; commands change it between cycles. A [[simulation.Runner]] drives it in
 *  wall-clock time.
 */
package object simulation
