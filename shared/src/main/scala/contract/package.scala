package it.grypho.scala.aiace

/** The contract between the simulation, the plant models and the controllers.
 *
 *  One package split over two projects: this half, in `shared`, holds what the browser renders and
 *  validates - variable and CV descriptors, values, parameter schemas, modes, events, status, phases -
 *  with their JSON codecs; the controller traits (`ControllerKind`, `Controller`, `StepInput`, `StepOutput`)
 *  live in the `controllers` half, the controller library. The plant-model traits are the demonstration's
 *  own, in `plantmodel`. A controller may import this package, Leonardo, ujson and the standard library, nothing
 *  else: that is the seam along which the controllers became a library.
 */
package object contract
