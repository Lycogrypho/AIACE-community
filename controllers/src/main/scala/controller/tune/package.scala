package it.grypho.scala.aiace
package controller

/** Autotuning, whatever the kind (AIACE F_0112, AIACE DesignNotes 6.8): the test case ([[tune.TuningScript]]), the closed loop on
 *  an identified ARX model ([[tune.ArxLoop]]), the score ([[tune.Score]]), the pattern search ([[tune.Search]]), and
 *  the [[tune.Tunable]] trait the server drives a search through. Each kind states its own tuned variables. A
 *  controller package, under the seam of AIACE DesignNotes 1.2.
 */
package object tune
