package it.grypho.scala.aiace

/** Plant models (AIACE DesignNotes Q19, AIACE Q20): the simulated process a controller drives without seeing it.
 *
 *  The one kind is equation-defined - a JSON document whose equations are Leonardo expressions, parsed,
 *  checked and compiled once when loaded ([[plantmodel.EquationKind]]), and refused as a whole on any
 *  fault; a model is an immutable value integrated by RK4 ([[plantmodel.EquationModel]]), its algebraic unknowns
 *  solved by Leonardo's `nsolve` at every evaluation (AIACE F_0037). The shipped
 *  documents are listed by [[plantmodel.PlantModels]]. A plant model never reaches a controller (guarded by
 *  `checkImportSeam`).
 */
package object plantmodel
