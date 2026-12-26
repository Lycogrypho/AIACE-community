package it.grypho.scala.aiace
package controller

/** What every controller kind that learns shares (AIACE F_0112): the cycle record ([[identify.Record]]), the ARX model it
 *  identifies ([[identify.ArxModel]]), Learn's excitation and learning limits, identification and the errors a model
 *  is judged by ([[identify.Identification]]), and time-shared Hybrid's state and rules ([[identify.Relearn]]).
 *  Kind-neutral: each kind's own Learn and Hybrid steps use it. A controller package, under the seam of AIACE DesignNotes
 *  1.2 (guarded by `checkImportSeam`).
 */
package object identify
