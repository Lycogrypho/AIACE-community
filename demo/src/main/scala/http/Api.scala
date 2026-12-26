package it.grypho.scala.aiace
package http

import com.sun.net.httpserver.{Filter, HttpExchange, HttpHandler, HttpServer}
import protocol.*
import runtime.Hardening
import upickle.default.{read, write}

import java.io.IOException
import java.net.{InetSocketAddress, URLDecoder}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.{ConcurrentHashMap, ExecutorService, Executors, LinkedBlockingQueue, ScheduledExecutorService, ThreadFactory, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.control.NonFatal

/** The HTTP side of the server (AIACE DesignNotes Q24, AIACE Q37), on the JDK's `com.sun.net.httpserver` as SIGMA's:
 *
 *  - `GET /api/state` - the [[protocol.RunState]];
 *  - `POST /api/command` - one [[protocol.ClientCommand]]; 400 with the reason when refused;
 *  - `GET /api/stream` - server-sent events, one [[protocol.StreamMessage]] per redraw tick (at most 10 Hz);
 *  - `GET /api/diagram` - the plant model's P&ID;
 *  - `GET /api/csv?run=` - a recorded run as CSV (AIACE F_0024);
 *  - `GET /api/runs` - the recorded runs; `GET /api/runs/<id>/series?names=a,b` - chosen variables of one, by cycle,
 *    at most [[Session.SeriesPoints]] cycles and [[Api.MaxColumns]] names (AIACE F_0034);
 *  - `GET /api/export`, `POST /api/import` - the run's whole state as a JSON document, and back (AIACE F_0025);
 *  - `POST /api/scenario` - a scenario the operator wrote, checked and played (AIACE F_0152); with `?save=<file name>`, also
 *    saved into the scenario library (AIACE F_0153);
 *  - `/` and `/aiace-ui/...` - the page and its bundle, from the classpath.
 *
 *  The data contexts refuse a request whose `Host` is not this server's loopback address or whose `Origin`
 *  is another site: binding to loopback keeps the network out, not a web page in a browser on the same
 *  machine (cross-site requests, DNS rebinding). Bound to every interface, they also refuse a peer on another
 *  machine unless the network is trusted (AIACE F_0217).
 *
 *  @param session    the session it serves
 *  @param host       the address to bind, loopback by default (AIACE O1)
 *  @param port       the port; 0 lets the system choose, read it back from [[boundPort]]
 *  @param maxStreams the stream clients served at once; one more is refused with 503
 *  @param trusted    whether a peer on another machine may reach the data (`--trusted-network`)
 *  @param publicPort the port the host publishes the server on, accepted in `Host` beside the bound one
 */
final class Api(session: Session, host: String = "127.0.0.1", port: Int = Api.DefaultPort, maxStreams: Int = Api.MaxStreams,
                trusted: Boolean = false, publicPort: Option[Int] = None):

  private val clients = ConcurrentHashMap.newKeySet[LinkedBlockingQueue[String]]()
  private val streams = AtomicInteger(0)
  @volatile private var running = Option.empty[(HttpServer, ExecutorService, ScheduledExecutorService)]
  @volatile private var lastStatus = Option.empty[(Boolean, Option[SpeedSetting], Long, Option[String])]

  /** The port bound, once started. */
  def boundPort: Int = running.map(_._1.getAddress.getPort).getOrElse(port)

  /** Where the page is. */
  def url: String = s"http://$host:$boundPort/"

  /** Binds and starts serving, and starts the redraw tick. */
  def start(): Unit =
    Api.limitRequestTime()
    val server = HttpServer.create(InetSocketAddress(host, port), 0)
    // Bounded: a stream holds its thread for life, and at most `maxStreams` are served; the rest answer in
    // milliseconds, waiting in the pool's queue when every thread is busy (AIACE F_0100).
    val pool = Hardening.pool(maxStreams + Api.FreeThreads, "aiace-http")
    server.setExecutor(pool)
    val data = Vector(
      server.createContext("/api/state", handle(stateHandler)),
      server.createContext("/api/command", handle(commandHandler)),
      server.createContext("/api/stream", handle(streamHandler)),
      server.createContext("/api/diagram", handle(diagramHandler)),
      server.createContext("/api/csv", handle(csvHandler)),
      server.createContext("/api/runs", handle(runsHandler)),
      server.createContext("/api/export", handle(exportHandler)),
      server.createContext("/api/import", handle(importHandler)),
      server.createContext("/api/scenario", handle(scenarioHandler)))
    data.foreach(_.getFilters.add(originFilter))
    server.createContext("/aiace-ui", handle(staticHandler))
    server.createContext("/", handle(indexHandler))
    server.start()
    val ticker = Executors.newSingleThreadScheduledExecutor(Api.daemons("aiace-stream"))
    ticker.scheduleAtFixedRate(() => tick(), Api.TickMillis, Api.TickMillis, TimeUnit.MILLISECONDS)
    running = Some((server, pool, ticker))

  /** Stops serving; the open streams end. */
  def stop(): Unit =
    running.foreach { (server, pool, ticker) =>
      ticker.shutdownNow()
      server.stop(0)
      pool.shutdownNow()
    }
    running = None
    clients.clear()

  /** One redraw tick: what the run reported since the last, to every stream - only when there is something
   *  new, so an idle paused run sends only keepalives. */
  private def tick(): Unit =
    try
      val m      = session.drain(Api.MaxCyclesPerMessage)
      val status = (m.running, m.speed, m.overruns, m.failure)
      if m.cycles.nonEmpty || m.events.nonEmpty || !lastStatus.contains(status) then
        lastStatus = Some(status)
        val payload = s"data: ${write(m)}\n\n"
        clients.forEach(q => Api.enqueue(q, payload))
    catch case NonFatal(_) => ()   // the tick must survive one bad message; the next one carries on

  private def handle(h: HttpExchange => Unit): HttpHandler = exchange =>
    try h(exchange)
    catch case NonFatal(e) =>
      val (body, log) = Api.failure(s"${exchange.getRequestMethod} ${exchange.getRequestURI.getPath}", e)
      System.err.println(log)
      e.printStackTrace()
      Try(Api.json(exchange, 500, body))
      ()

  private val originFilter: Filter = new Filter:
    def description: String = "refuses requests from another site, host name or machine"
    def doFilter(exchange: HttpExchange, chain: Filter.Chain): Unit =
      val headers = exchange.getRequestHeaders
      if Api.admitted(exchange.getRemoteAddress, trusted) &&
         Api.allowed(Option(headers.getFirst("Host")), Option(headers.getFirst("Origin")), boundPort,
                     Option(headers.getFirst("Sec-Fetch-Site")), publicPort) then chain.doFilter(exchange)
      else
        Api.noSniff(exchange)
        exchange.sendResponseHeaders(403, -1)
        exchange.close()

  private def only(method: String, exchange: HttpExchange)(body: => Unit): Unit =
    if exchange.getRequestMethod == method then body
    else
      Api.noSniff(exchange)
      exchange.sendResponseHeaders(405, -1)
      exchange.close()

  private def stateHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    session.state match
      case Right(s) => Api.json(exchange, 200, write(s))
      case Left(e)  => Api.json(exchange, 503, Api.error(e))
  }

  private def commandHandler(exchange: HttpExchange): Unit = only("POST", exchange) {
    Api.body(exchange, Api.MaxCommandBytes) match
      case None => Api.json(exchange, 413, Api.error(s"a command is at most ${Api.MaxCommandBytes} bytes"))
      case Some(body) =>
        Try(read[ClientCommand](body)).toEither.left.map(e => s"malformed command: ${e.getMessage}").flatMap(session.command) match
          case Right(())   => Api.json(exchange, 200, ujson.Obj("ok" -> true).render())
          case Left(error) => Api.json(exchange, 400, Api.error(error))
  }

  private def streamHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    // Reserved before the headers go out, so a client that has its 200 has its place (AIACE F_0100).
    if streams.incrementAndGet() > maxStreams then
      streams.decrementAndGet()
      Api.json(exchange, 503, Api.error(s"at most $maxStreams streams at once: close another page of this run"))
    else
      try stream(exchange)
      finally streams.decrementAndGet()
  }

  private def stream(exchange: HttpExchange): Unit =
    val h = exchange.getResponseHeaders
    h.set("Content-Type", "text/event-stream; charset=UTF-8")
    h.set("Cache-Control", "no-cache")
    Api.noSniff(exchange)
    exchange.sendResponseHeaders(200, 0)
    val out   = exchange.getResponseBody
    val queue = Api.streamQueue()
    clients.add(queue)
    try
      out.write(": connected\n\n".getBytes(StandardCharsets.UTF_8))
      out.flush()
      while running.isDefined do
        // poll answers null on timeout: absorbed here, as a keepalive comment.
        val payload = Option(queue.poll(Api.KeepaliveSeconds, TimeUnit.SECONDS)).getOrElse(": keepalive\n\n")
        out.write(payload.getBytes(StandardCharsets.UTF_8))
        out.flush()
    catch
      case _: IOException          => ()   // the browser went away
      case _: InterruptedException => ()   // the server stopped
    finally
      clients.remove(queue)
      Try(out.close())

  private def diagramHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    session.diagram match
      case Some((bytes, kind)) => Api.bytes(exchange, 200, kind, bytes)
      case None                => Api.json(exchange, 404, Api.error("this plant model has no diagram"))
  }

  private def exportHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    session.exportDocument match
      case Left(e) => Api.json(exchange, 503, Api.error(e))
      case Right(doc) =>
        exchange.getResponseHeaders.set("Content-Disposition", "attachment; filename=\"aiace-run.json\"")
        Api.json(exchange, 200, doc)
  }

  private def importHandler(exchange: HttpExchange): Unit = only("POST", exchange) {
    Api.body(exchange, Api.MaxImportBytes) match
      case None => Api.json(exchange, 413, Api.error(s"an export document is at most ${Api.MaxImportBytes} bytes"))
      case Some(text) =>
        session.importDocument(text) match
          case Right(())   => Api.json(exchange, 200, ujson.Obj("ok" -> true).render())
          case Left(error) => Api.json(exchange, 400, Api.error(error))
  }

  private def scenarioHandler(exchange: HttpExchange): Unit = only("POST", exchange) {
    Api.body(exchange, Api.MaxScenarioBytes) match
      case None => Api.json(exchange, 413, Api.error(s"a scenario is at most ${Api.MaxScenarioBytes} bytes"))
      case Some(text) =>
        // `?save=<file name>` saves it into the library too (AIACE F_0153).
        val save = Option(exchange.getRequestURI.getRawQuery).getOrElse("").split('&').collectFirst {
          case q if q.startsWith("save=") =>
            Try(URLDecoder.decode(q.drop(5), StandardCharsets.UTF_8)).getOrElse(q.drop(5))
        }
        session.playUploaded(text, save) match
          case Right(())   => Api.json(exchange, 200, ujson.Obj("ok" -> true).render())
          case Left(error) => Api.json(exchange, 400, Api.error(error))
  }

  private def csvHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    val run = Option(exchange.getRequestURI.getQuery).getOrElse("").split('&').collectFirst {
      case q if q.startsWith("run=") => q.drop(4).toLongOption
    }.flatten
    run match
      case None => Api.json(exchange, 400, Api.error("/api/csv?run=<id>"))
      case Some(id) =>
        session.csv(id) { file =>
          exchange.getResponseHeaders.set("Content-Disposition", s"attachment; filename=\"aiace-run-$id.csv\"")
          Api.file(exchange, "text/csv; charset=UTF-8", file)
        }.left.foreach(e => Api.json(exchange, 404, Api.error(e)))
  }

  private def runsHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    exchange.getRequestURI.getPath match
      case "/api/runs" | "/api/runs/" =>
        session.runs.fold(e => Api.json(exchange, 404, Api.error(e)), runs => Api.json(exchange, 200, write(runs)))
      case Api.SeriesPath(id) =>
        Api.names(Option(exchange.getRequestURI.getRawQuery)) match
          case Left(e)      => Api.json(exchange, 400, Api.error(e))
          case Right(names) =>
            id.toLongOption.toRight(s"no run $id").flatMap(session.series(_, names))
              .fold(e => Api.json(exchange, 404, Api.error(e)), s => Api.json(exchange, 200, write(s)))
      case other => Api.json(exchange, 404, Api.error(s"no $other: /api/runs or /api/runs/<id>/series?names=a,b"))
  }

  private def staticHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    Api.safeStatic(exchange.getRequestURI.normalize().getPath) match
      case None => Api.json(exchange, 403, Api.error("outside the UI's resources"))
      case Some(path) =>
        Option(getClass.getResourceAsStream(path)) match
          case None     => Api.json(exchange, 404, Api.error(s"no $path"))
          case Some(in) =>
            val bytes = try in.readAllBytes() finally in.close()
            Api.bytes(exchange, 200, Api.contentType(path), bytes)
  }

  private def indexHandler(exchange: HttpExchange): Unit = only("GET", exchange) {
    if exchange.getRequestURI.getPath != "/" then Api.json(exchange, 404, Api.error("not found"))
    else
      val page = Option(getClass.getResourceAsStream("/aiace-ui/index.html")).map(in => try in.readAllBytes() finally in.close())
      Api.bytes(exchange, 200, "text/html; charset=UTF-8", page.getOrElse(Api.NoUiPage.getBytes(StandardCharsets.UTF_8)))
  }

/** The server's constants and helpers. */
object Api:

  /** The port when none is given. */
  val DefaultPort = 8080

  /** The redraw tick (AIACE Q24: at most 10 Hz, independent of the cycle rate). */
  private val TickMillis = 100L

  /** The most cycles one message carries: an unthrottled run computes ~1400 cycles per tick (0.07 ms each, AIACE Q35),
   *  more than a chart can show; the rest are counted as skipped (the database keeps them all, AIACE F_0024). */
  val MaxCyclesPerMessage = 200

  private val KeepaliveSeconds = 30L

  /** The largest command body: a command is a few hundred bytes; a body is read no further than this (AIACE F_0056,
   *  METHODOLOGY 9: cap anything a user can drive). */
  val MaxCommandBytes: Int = 64 * 1024

  /** The largest import: an export is a few KiB (measured in ApiSpec, which holds this cap above 100 times one). */
  val MaxImportBytes: Int = 16 * 1024 * 1024

  /** The largest uploaded scenario (AIACE F_0152): [[simulation.Scenario.MaxEvents]] events of about 60 bytes each fit. */
  val MaxScenarioBytes: Int = app.ScenarioLibrary.MaxBytes

  /** The messages a stream client may have waiting - five seconds of ticks; a client that stops reading loses the
   *  oldest, as a slow page already loses cycles (AIACE F_0056). */
  val MaxQueued: Int = 50

  /** A stream client's queue, bounded. */
  def streamQueue(): LinkedBlockingQueue[String] = LinkedBlockingQueue[String](MaxQueued)

  /** Queues a message, dropping the oldest while the queue is full. */
  def enqueue(q: LinkedBlockingQueue[String], payload: String): Unit =
    while !q.offer(payload) do q.poll()

  /** The request's body as text, or nothing if it is longer than `max` bytes ([[runtime.Hardening.body]]). */
  private def body(exchange: HttpExchange, max: Int): Option[String] = Hardening.body(exchange, max)

  /** The headers every response carries ([[runtime.Hardening.secure]]): no sniffing, no framing - a page on another
   *  site could frame this one and lure a click on Reset or a setpoint (AIACE F_0110). */
  private def noSniff(exchange: HttpExchange): Unit = Hardening.secure(exchange)

  private val NoUiPage =
    """<!doctype html><html><head><meta charset="utf-8"><title>AIACE</title></head>
      |<body><h1>AIACE</h1><p>The server runs; the user interface is not built yet (AIACE F_0023).
      |<a href="/api/state">/api/state</a> shows the run.</p></body></html>""".stripMargin

  /** Whether a request may reach the data: its `Host` is this server's loopback name and port - or the port the host
   *  publishes it on, for a container (AIACE F_0217) - its `Origin`, if any, is the same, and its `Sec-Fetch-Site`, if the
   *  browser sends one, says the page itself or the user asked - a foreign page's `<img>` or no-cors fetch carries the
   *  right `Host` and no `Origin`, and held the stream's slots (AIACE F_0137). The headers guard against a browser only: any
   *  other client sets them, which [[admitted]] answers.
   *
   *  @param host       the `Host` header
   *  @param origin     the `Origin` header
   *  @param port       the server's port
   *  @param fetchSite  the `Sec-Fetch-Site` header
   *  @param publicPort the port the host publishes the server on, when it is not the server's own
   *  @return whether the request may go on
   */
  def allowed(host: Option[String], origin: Option[String], port: Int, fetchSite: Option[String] = None,
              publicPort: Option[Int] = None): Boolean =
    val names = (port +: publicPort.toSeq).flatMap(p => Seq(s"127.0.0.1:$p", s"localhost:$p")).toSet
    host.exists(names) && origin.forall(o => names.exists(n => o == s"http://$n")) &&
      fetchSite.forall(s => s == "same-origin" || s == "none")

  /** Whether a peer may reach the data: one on this machine always, any other only on a network the operator
   *  declared trusted (`--trusted-network`, AIACE F_0217) - listening on every interface must not hand the run to whoever
   *  sends a loopback `Host`.
   *
   *  @param peer    the peer's address; an unresolved one is not loopback
   *  @param trusted whether the operator trusts the network the server listens on
   *  @return whether the request may go on
   */
  def admitted(peer: InetSocketAddress, trusted: Boolean): Boolean =
    trusted || Option(peer).flatMap(p => Option(p.getAddress)).exists(_.isLoopbackAddress)

  /** The classpath resource for a static path under `/aiace-ui/`, if it stays there. */
  private def safeStatic(path: String): Option[String] =
    Option(path).filter(p => p.startsWith("/aiace-ui/") && !p.contains("..") && !p.contains("\\"))

  /** The content type of a file, by its extension. */
  def contentType(name: String): String =
    name.toLowerCase.split('.').lastOption match
      case Some("js")   => "application/javascript"
      case Some("css")  => "text/css"
      case Some("html") => "text/html; charset=UTF-8"
      case Some("svg")  => "image/svg+xml"
      case Some("png")  => "image/png"
      case Some("json") => "application/json"
      case _            => "application/octet-stream"

  /** A handler's failure: the answer, generic - an exception's text can carry file paths or SQL - and the line for
   *  the server's log, which has the details (AIACE F_0100).
   *
   *  @param where the request, e.g. `GET /api/csv`
   *  @param e     what was thrown
   *  @return the 500's body and the log line
   */
  def failure(where: String, e: Throwable): (String, String) =
    val (message, log) = Hardening.failure("aiace", where, e)
    (error(message), log)

  /** The stream clients served at once: a page opens one, and a browser opens at most six connections to a host.
   *  Each holds a thread for its life, so one more is refused with 503 (AIACE F_0100). */
  val MaxStreams = 8

  /** The most variables one series request names: a comparison chart's, kept small so a request stays cheap
   *  (AIACE F_0034). */
  val MaxColumns = 8

  private val SeriesPath = """/api/runs/(\d{1,18})/series""".r

  /** The `names` of a series request: comma-separated, each URL-decoded, one to [[MaxColumns]] of them.
   *
   *  @param query the raw query, if any
   */
  private[http] def names(query: Option[String]): Either[String, Vector[String]] =
    val usage = s"/api/runs/<id>/series?names=a,b - 1 to $MaxColumns names"
    query.getOrElse("").split('&').collectFirst { case q if q.startsWith("names=") => q.drop(6) } match
      case None => Left(usage)
      case Some(raw) =>
        Try(raw.split(',').toVector.map(URLDecoder.decode(_, StandardCharsets.UTF_8)).filter(_.nonEmpty)).toOption
          .filter(n => n.nonEmpty && n.size <= MaxColumns).toRight(usage)

  /** The threads beyond the streams', for every other request: those answer in milliseconds. */
  private val FreeThreads = 8

  /** How long reading one request may take, in seconds (the JDK's `sun.net.httpserver.maxReqTime`, unlimited by
   *  default): a client that connects and sends nothing, or a request slowly, no longer holds a thread for ever. A
   *  16 MiB import over loopback takes well under a second. The response's time stays unlimited - a stream is one
   *  long response, and the JDK times a body-less GET only until its headers are read (AIACE F_0100). */
  val MaxRequestSeconds = 20

  /** Sets [[MaxRequestSeconds]] unless the command line gave a value. The JDK reads it once, when its first server
   *  starts in this JVM: set before that. */
  private def limitRequestTime(): Unit = Hardening.limitRequestTime(MaxRequestSeconds)

  /** A file as the response's body, copied, never read whole into memory.
   *
   *  @param exchange    the exchange
   *  @param contentType its content type
   *  @param path        the file
   */
  private def file(exchange: HttpExchange, contentType: String, path: Path): Unit =
    exchange.getResponseHeaders.set("Content-Type", contentType)
    noSniff(exchange)
    val size = Files.size(path)
    exchange.sendResponseHeaders(200, if size == 0 then -1 else size)
    val out = exchange.getResponseBody
    try Files.copy(path, out) finally out.close()

  private def error(message: String): String = ujson.Obj("error" -> message).render()

  private def json(exchange: HttpExchange, status: Int, body: String): Unit =
    bytes(exchange, status, "application/json; charset=UTF-8", body.getBytes(StandardCharsets.UTF_8))

  private def bytes(exchange: HttpExchange, status: Int, contentType: String, body: Array[Byte]): Unit =
    exchange.getResponseHeaders.set("Content-Type", contentType)
    noSniff(exchange)
    exchange.sendResponseHeaders(status, if body.isEmpty then -1 else body.length.toLong)
    val out = exchange.getResponseBody
    try out.write(body) finally out.close()

  private def daemons(name: String): ThreadFactory = Hardening.daemons(name)
