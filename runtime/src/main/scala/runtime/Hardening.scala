package it.grypho.scala.aiace
package runtime

import com.sun.net.httpserver.HttpExchange

import java.nio.charset.StandardCharsets
import java.util.concurrent.{ExecutorService, Executors, ThreadFactory}

/** The hardening of an HTTP server on the JDK's `com.sun.net.httpserver` (AIACE F_0056, AIACE F_0100, AIACE F_0110; METHODOLOGY 9: cap
 *  anything a client can drive). Defined once, for the demonstration server and the Advanced Controller Application
 *  alike (AIACE F_0160).
 */
object Hardening:

  /** The JDK's system property bounding the time to read one request. */
  val RequestTimeProperty = "sun.net.httpserver.maxReqTime"

  /** The headers every response carries: take the content type as given, never guess one (AIACE F_0056); never be
   *  framed - a page on another site could frame this one and lure a click (clickjacking, AIACE F_0110); and run no script
   *  but the server's own files - no inline code, no `eval`, no `javascript:` link, whatever a served drawing
   *  carries (AIACE F_0247). No `default-src` in the policy: it would bind a page's inline styles too.
   *
   *  @param exchange the exchange whose response gets them
   */
  def secure(exchange: HttpExchange): Unit =
    val h = exchange.getResponseHeaders
    h.set("X-Content-Type-Options", "nosniff")
    h.set("X-Frame-Options", "DENY")
    h.set("Content-Security-Policy", "frame-ancestors 'none'; script-src 'self'")

  /** The request's body as text, or nothing if it is longer than `max` bytes - read no further than that.
   *
   *  @param exchange the exchange
   *  @param max      the largest body accepted, in bytes
   */
  def body(exchange: HttpExchange, max: Int): Option[String] =
    val bytes = exchange.getRequestBody.readNBytes(max + 1)
    Option.when(bytes.length <= max)(String(bytes, StandardCharsets.UTF_8))

  /** A handler's failure: the answer, generic - an exception's text can carry file paths or SQL - and the line for
   *  the server's log, which has the details (AIACE F_0100).
   *
   *  @param server the server's name, prefixing the log line
   *  @param where  the request, e.g. `GET /api/csv`
   *  @param e      what was thrown
   *  @return the message to answer and the log line
   */
  def failure(server: String, where: String, e: Throwable): (String, String) =
    ("internal error: the server's log has the details", s"$server: $where failed - $e")

  /** Bounds the time to read one request, unless the command line gave a value. The JDK reads the property once, when
   *  its first server starts in this JVM: call this before that. A response's time stays unlimited - a stream is one
   *  long response (AIACE F_0100).
   *
   *  @param seconds the limit
   */
  def limitRequestTime(seconds: Int): Unit =
    sys.props.getOrElseUpdate(RequestTimeProperty, seconds.toString)
    ()

  /** Threads that never keep the JVM alive.
   *
   *  @param name every thread's name
   */
  def daemons(name: String): ThreadFactory = r =>
    val t = Thread(r, name)
    t.setDaemon(true)
    t

  /** A fixed pool of daemon threads: a server's requests wait in its queue rather than start a thread each.
   *
   *  @param threads the pool's size
   *  @param name    every thread's name
   */
  def pool(threads: Int, name: String): ExecutorService = Executors.newFixedThreadPool(threads, daemons(name))
