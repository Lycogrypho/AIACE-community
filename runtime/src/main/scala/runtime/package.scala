package it.grypho.scala.aiace

/** What the demonstration server and the Advanced Controller Application share and is neither a controller nor the
 *  contract: the injectable wall clock, the hardening every HTTP server of AIACE
 *  applies - security headers, a bounded body read, a generic 500, a request-time limit, daemon threads in a bounded
 *  pool -, the job queue and the JDBC plumbing of every store. It depends on the JDK alone: a
 *  store's driver is its application's.
 */
package object runtime
