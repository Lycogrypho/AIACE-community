package it.grypho.scala.aiace

/** The controller kinds (AIACE Q8, AIACE Q19): each sees the variables' descriptors and the values exchanged each cycle, never the
 *  plant model (AIACE O4), and reaches only the contract, its own packages, `expression`, Leonardo, ujson and the standard
 *  library - the seam `checkImportSeam` guards, so that the controllers can leave as a library.
 *
 *  - `pid`: the multivariable PID.
 *  - `trivial`: `hold` and `follow`, which learn and control nothing, for commissioning.
 *  - `identify`: what the kinds learn with - the PRBS experiment, ARX identification, Hybrid's rules.
 *  - `tune`: what they autotune with - the closed loop on the identified model, the score, the search.
 *
 *  Their configurations for the shipped plant model are the application's (`app.Controllers`).
 */
package object controller
