package it.grypho.scala.aiace
package controller

/** Autotuning, whatever the kind: the test case ([[tune.TuningScript]]), the closed loop on
 *  an identified ARX model ([[tune.ArxLoop]]), the score ([[tune.Score]]), the pattern search ([[tune.Search]]), and
 *  the [[tune.Tunable]] trait the server drives a search through. Each kind states its own tuned variables. A
 *  controller package: it reaches the contract, its own packages, Leonardo and the standard library only.
 */
package object tune
