package it.grypho.scala.aiace
package http

import org.scalatest.{BeforeAndAfterAll, Suite}
import protocol.{ClientCommand, RunState}
import upickle.default.{read, write}

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.time.Duration

/** A suite with the API served on a session of `uf-test`, at an ephemeral port, and a client for it (AIACE F_0202: the
 *  API's suites share it).
 *
 *  Published in aiace-demo's tests JAR (classifier `tests`): its public signatures stay within a major version.
 */
trait ServedApi extends BeforeAndAfterAll:
  this: Suite =>

  // Only a bound on a hang: a request answers in milliseconds, but the first to a cold server timed out at 5 s once,
  // with the autotuning suites saturating the CPU in parallel (2026-11-15). The connection waits as long (F_0041, AIACE
  // F_0257): a connect timer starved on a saturated CPU fires after the connection is made, reported as "request timed
  // out". Declared above `client`: a trait's vals initialise in order.
  protected val Patience = Duration.ofSeconds(30)

  protected val session = Session.open("uf-test").fold(e => fail(e), identity)
  protected val api     = Api(session, "127.0.0.1", 0)
  protected val client  = HttpClient.newBuilder().connectTimeout(Patience).build()

  override def beforeAll(): Unit = api.start()
  override def afterAll(): Unit =
    api.stop()
    session.close()

  protected def uri(path: String) = URI.create(s"http://127.0.0.1:${api.boundPort}$path")

  protected def get(path: String, headers: (String, String)*) =
    val b = HttpRequest.newBuilder(uri(path)).timeout(Patience).GET()
    headers.foreach((k, v) => b.header(k, v))
    client.send(b.build(), HttpResponse.BodyHandlers.ofString())
  protected def post(command: String) =
    client.send(HttpRequest.newBuilder(uri("/api/command")).timeout(Patience)
      .header("Content-Type", "application/json").POST(HttpRequest.BodyPublishers.ofString(command)).build(),
      HttpResponse.BodyHandlers.ofString())
  protected def send(c: ClientCommand) = post(write(c))
  protected def state = read[RunState](get("/api/state").body())

  /** Polls until `p` holds, for at most two seconds: commands are applied between cycles, on the run's thread. */
  protected def eventually(p: RunState => Boolean): RunState =
    val deadline = System.nanoTime() + 2_000_000_000L
    Iterator.continually { Thread.sleep(10); state }.dropWhile(s => !p(s) && System.nanoTime() < deadline).next()