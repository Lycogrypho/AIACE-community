package it.grypho.scala.aiace
package controller

/** The trivial kinds (AIACE ACA-54, AIACE F_0176): `hold` ([[trivial.HoldKind]]) proposes the applied outputs, `follow`
 *  ([[trivial.FollowKind]]) drives each output from an input, scaled. They learn nothing and control nothing: they let
 *  commissioning test the chain from the PLC through the controller and back. A controller package, under the seam of
 *  AIACE DesignNotes 1.2 (guarded by `checkImportSeam`).
 */
package object trivial
