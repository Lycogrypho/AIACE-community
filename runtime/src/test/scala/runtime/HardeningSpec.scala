package it.grypho.scala.aiace
package runtime

import com.sun.net.httpserver.HttpServer
import org.scalatest.flatspec.AnyFlatSpec

import java.net.{InetSocketAddress, URI}
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.util.concurrent.TimeUnit

/** The hardening is what every AIACE server applies (AIACE F_0160): headers, a bounded read, a generic failure, daemon
 *  threads. */
class HardeningSpec extends AnyFlatSpec:

  /** A loopback server answering each body with its length, or 413 past `max` bytes; `f` gets its URL. */
  private def serving[A](max: Int)(f: URI => A): A =
    val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    val pool   = Hardening.pool(2, "hardening-spec")
    server.setExecutor(pool)
    server.createContext("/", exchange =>
      Hardening.secure(exchange)
      val (status, answer) = Hardening.body(exchange, max).fold((413, "too long"))(b => (200, b.length.toString))
      val bytes = answer.getBytes(StandardCharsets.UTF_8)
      exchange.sendResponseHeaders(status, bytes.length.toLong)
      val out = exchange.getResponseBody
      try out.write(bytes) finally out.close())
    server.start()
    try f(URI.create(s"http://127.0.0.1:${server.getAddress.getPort}/"))
    finally
      server.stop(0)
      pool.shutdownNow()
      pool.awaitTermination(5, TimeUnit.SECONDS)
      ()

  private def post(uri: URI, body: String): HttpResponse[String] =
    HttpClient.newHttpClient().send(HttpRequest.newBuilder(uri).POST(HttpRequest.BodyPublishers.ofString(body)).build(),
                                    HttpResponse.BodyHandlers.ofString())

  "Hardening" should "read a body up to its bound and refuse a longer one" in serving(8) { uri =>
    val fits = post(uri, "12345678")
    val over = post(uri, "123456789")
    assert(fits.statusCode == 200 && fits.body == "8")
    assert(over.statusCode == 413)
  }

  it should "refuse sniffing, framing and any script but the server's own on every response (AIACE F_0247)" in serving(8) { uri =>
    val h = post(uri, "x").headers
    val secured = h.firstValue("X-Content-Type-Options").orElse("") == "nosniff" &&
      h.firstValue("X-Frame-Options").orElse("") == "DENY" &&
      h.firstValue("Content-Security-Policy").orElse("") == "frame-ancestors 'none'; script-src 'self'"
    assert(secured)
  }

  it should "answer a failure generically and log its details" in {
    val (message, log) = Hardening.failure("srv", "GET /x", IllegalStateException("C:\\secret\\db"))
    assert(!message.contains("secret"))
    assert(log.startsWith("srv: GET /x failed") && log.contains("secret"))
  }

  it should "make daemon threads, named" in {
    val t = Hardening.daemons("aiace-test").newThread(() => ())
    assert(t.isDaemon && t.getName == "aiace-test")
  }

  "Clock.system" should "not return before its deadline" in {
    val deadline = Clock.system.nanos() + 2_000_000L
    Clock.system.sleepUntil(deadline)
    assert(Clock.system.nanos() >= deadline)
  }
