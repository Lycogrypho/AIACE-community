package it.grypho.scala.aiace

/** The server (AIACE DesignNotes Q2, AIACE Q24, AIACE Q37): one [[http.Session]] holding the run, served by [[http.Api]] on the
 *  JDK's HTTP server - state and commands as JSON, the run as server-sent events, the page and its bundle
 *  from the classpath. Loopback, single user (AIACE O1).
 */
package object http
