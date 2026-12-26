package it.grypho.scala.aiace

/** Leonardo expressions as AIACE reads them (AIACE F_0033, AIACE DesignNotes Q50): parsing, the free names, compilation to a
 *  function of numbers ([[expression.Expressions]]). Shared by the plant model's loader and a controller's
 *  structural hypothesis; it reaches Leonardo and the standard library only, so it can leave with the controllers as a
 *  library (guarded by `checkImportSeam`).
 */
package object expression
