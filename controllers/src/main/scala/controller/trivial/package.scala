package it.grypho.scala.aiace
package controller

/** The trivial kinds: `hold` ([[trivial.HoldKind]]) proposes the applied outputs, `follow`
 *  ([[trivial.FollowKind]]) drives each output from an input, scaled. They learn nothing and control nothing: they let
 *  commissioning test the chain from the PLC through the controller and back. A controller package: it reaches
 *  the contract, its own packages, Leonardo and the standard library only (guarded by `checkImportSeam`).
 */
package object trivial
