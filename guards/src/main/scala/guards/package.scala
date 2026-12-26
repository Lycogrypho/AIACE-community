package it.grypho.scala.aiace


/** The repository guards (AIACE F_0018, AIACE DesignNotes Q25, AIACE Q33): rules that can be broken without anything failing,
 *  turned into checks that fail - METHODOLOGY 12.5's source rules ([[guards.SourceRules]]) and the library
 *  seam of AIACE Q8 ([[guards.ImportSeam]]), over the one scan list of [[guards.Sources]]; Scaladoc free of
 *  warnings ([[guards.Scaladoc]]); the shipped definitions load ([[guards.Definitions]]); and, locally, the shared ID
 *  counter ([[guards.IdCounter]]).
 *
 *  Tooling, not product: outside the root aggregate, never published, run forked by `sbt checks`, whose
 *  answer is the exit code of [[guards.Guards]].
 */
package object guards
