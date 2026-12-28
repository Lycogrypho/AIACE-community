package it.grypho.scala.aiace

/** The server: one [[http.Session]] holding the run, served by [[http.Api]] on the
 *  JDK's HTTP server - state and commands as JSON, the run as server-sent events, the page and its bundle
 *  from the classpath. Loopback, single user.
 */
package object http
