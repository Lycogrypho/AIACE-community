package it.grypho.scala.aiace

/** Recording runs (AIACE F_0024, AIACE DesignNotes 8.1): `RunStore` writes runs, their cycles' samples and events into SQLite or H2
 *  over JDBC, in plain documented tables (an older file migrated by `Schema`), and streams a run's CSV from the result
 *  set; `Recorder` batches the writes on its own thread so that the simulation loop never waits on the disk.
 */
package object persistence
