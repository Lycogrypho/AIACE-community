package it.grypho.scala.aiace

/** What the demonstration server and the Advanced Controller Application share and is neither a controller nor the
 *  contract (AIACE F_0160, AIACE DesignNotes 13.3): the injectable wall clock, the hardening every HTTP server of AIACE
 *  applies - security headers, a bounded body read, a generic 500, a request-time limit, daemon threads in a bounded
 *  pool -, the job queue (AIACE F_0161) and the JDBC plumbing of every store (AIACE F_0170). It depends on the JDK alone: a
 *  store's driver is its application's.
 */
package object runtime
