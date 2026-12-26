package it.grypho.scala.aiace
package http

import contract.*
import org.scalatest.flatspec.AnyFlatSpec
import protocol.*
import upickle.default.{read, write}

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.time.Duration
import java.util.concurrent.{Executors, TimeUnit}
import scala.jdk.CollectionConverters.*

class ApiSpec extends AnyFlatSpec with ServedApi:

  "The API suites' client" should "wait for a connection as long as for an answer (F_0041, AIACE F_0257)" in {
    val bound = client.connectTimeout().orElse(Duration.ZERO)
    assert(client.connectTimeout().isEmpty || bound.compareTo(Patience) >= 0, bound)
  }

  "An uploaded scenario" should "be saved into the library under its file's name when asked to (AIACE F_0153)" in {
    val dir = java.nio.file.Files.createTempDirectory("aiace-library")
    val lib = app.ScenarioLibrary(dir.resolve(app.ScenarioLibrary.Directory))
    val own = Session.open("uf-test", library = Some(lib)).fold(e => fail(e), identity)
    val srv = Api(own, "127.0.0.1", 0)
    srv.start()
    try
      def upload(query: String) =
        client.send(HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:${srv.boundPort}/api/scenario$query")).timeout(Patience)
          .POST(HttpRequest.BodyPublishers.ofString("""{"format": 1, "name": "n", "description": "d", "events": [{"at": 0, "mode": "Learn", "unless": "model"}]}""")).build(),
          HttpResponse.BodyHandlers.ofString())
      assert(upload("").statusCode == 200 && lib.names.isEmpty, "not asked: not saved")
      val saved = upload("?save=my%20day.json")
      assert(saved.statusCode == 200 && lib.names == Vector("my-day"), saved.body())
      assert(upload("?save=%E2%82%AC.json").statusCode == 400, "no name left")
    finally
      srv.stop()
      own.close()
      lib.names.foreach(lib.delete)
      java.nio.file.Files.deleteIfExists(lib.dir)
      java.nio.file.Files.deleteIfExists(dir)
  }

  "A stream client beyond the cap" should "be refused with 503, while every other request is still served (AIACE F_0100)" in {
    // Its own server and session: streams left open here must not count against the other tests' cap.
    val own   = Session.open("uf-test").fold(e => fail(e), identity)
    val small = Api(own, "127.0.0.1", 0, maxStreams = 2)
    small.start()
    try
      def at(path: String) = HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:${small.boundPort}$path")).timeout(Patience).GET().build()
      val open    = Vector.fill(2)(client.send(at("/api/stream"), HttpResponse.BodyHandlers.ofInputStream()))
      // An input stream, read only if refused: an accepted stream's body never ends.
      val third   = client.send(at("/api/stream"), HttpResponse.BodyHandlers.ofInputStream())
      val served  = client.send(at("/api/state"), HttpResponse.BodyHandlers.ofString())
      val refusal = if third.statusCode == 200 then "" else String(third.body().readAllBytes(), "UTF-8")
      (open :+ third).foreach(_.body().close())
      assert(open.map(_.statusCode) == Vector(200, 200))
      assert(third.statusCode == 503 && refusal.contains("stream"), refusal)
      assert(served.statusCode == 200)
    finally
      small.stop()
      own.close()
  }

  "A handler's failure" should "answer a generic message, the details going to the log only (AIACE F_0100)" in {
    val (body, log) = Api.failure("GET /api/csv", IllegalStateException("C:\\secret\\aiace.sqlite: SQL [SELECT ...]"))
    assert(!body.contains("secret") && body.contains("error"), body)
    assert(log.contains("GET /api/csv") && log.contains("secret"), log)
  }

  "GET /api/state" should "describe the plant model and the run" in {
    val r = get("/api/state")
    assert(r.statusCode == 200)
    val s = read[RunState](r.body())
    assert(s.plantModel == "uf-test" && s.mvs.map(_.name) == Vector("P1", "FCV1", "FCV2"))
    assert(s.phase.contains("Start") && s.station == Station.Manual && !s.running)
  }

  "POST /api/command" should "apply a valid command" in {
    assert(send(ClientCommand.EnterPhase("Process")).statusCode == 200)
    assert(eventually(_.phase.contains("Process")).phase.contains("Process"))
  }

  it should "refuse an invalid command with 400 and the reason, a malformed one too, and another method with 405" in {
    val refused = send(ClientCommand.SetManualMv("FCV2", 120))
    assert(refused.statusCode == 400 && refused.body().contains("OutOfRange"), refused.body())
    assert(post("{not json").statusCode == 400)
    assert(send(ClientCommand.Reset("nope", 1.0, 0, None)).statusCode == 400)
    assert(send(ClientCommand.Reset("uf-test", 1.0, 0, Some("neural"))).statusCode == 400)
    assert(get("/api/command").statusCode == 405)
  }

  it should "run, step and pause the run" in {
    val before = state.cycle
    assert(send(ClientCommand.Step).statusCode == 200)
    assert(eventually(_.cycle == before + 1).cycle == before + 1)
    send(ClientCommand.Run(SpeedSetting.PerSecond(50)))
    assert(eventually(s => s.running && s.cycle > before + 3).cycle > before + 3)
    send(ClientCommand.Pause)
    assert(!eventually(!_.running).running)
  }

  it should "reset to a new run of a plant model, with its Ts and seed" in {
    assert(send(ClientCommand.Reset("uf-test", 0.5, 7, None)).statusCode == 200)
    val s = eventually(_.ts == 0.5)
    assert(s.ts == 0.5 && s.seed == 7 && s.cycle == 0 && s.phase.contains("Start"))
  }

  it should "bind the PID at reset, with its CVs and schema, its Ts taken from the run (AIACE F_0203)" in {
    assert(send(ClientCommand.Reset("uf-test", 0.5, 7, Some("pid"))).statusCode == 200)
    val s = eventually(_.controller.contains("pid"))
    assert(s.controller.contains("pid") && s.cvs.map(_.name) == Vector("FT2", "FT1", "dP") && s.controllerKinds.map(_.id) == Vector("pid"))
    assert(s.controllerParameters.real("ts").contains(0.5), "the PID's Ts is the run's")
    assert(send(ClientCommand.Reset("uf-test", 1.0, 0, None)).statusCode == 200)
    assert(eventually(_.controller.isEmpty).controller.isEmpty)
  }

  "A shipped scenario" should "play on the PID when the run can, and be refused, with the reason, when it cannot (AIACE F_0203)" in {
    assert(send(ClientCommand.Reset("uf-test", 1.0, 0, None)).statusCode == 200)
    val refused = send(ClientCommand.PlayScenario("nominal-day"))
    assert(refused.statusCode == 400 && refused.body().contains("FT2"), "without a controller its setpoints name no CV")
    assert(send(ClientCommand.Reset("uf-test", 1.0, 0, Some("pid"))).statusCode == 200)
    assert(send(ClientCommand.PlayScenario("nominal-day")).statusCode == 200)
    send(ClientCommand.Step)
    assert(eventually(_.phase.contains("Process")).station == Station.Auto)
    assert(send(ClientCommand.PlayScenario("nope")).statusCode == 400)
  }

  "Recording" should "record the model the PID's Learn identifies, and the run's controller (AIACE F_0103, AIACE F_0203)" in {
    val file = java.nio.file.Files.createTempDirectory("aiace-api").resolve("p.sqlite")
    val db   = persistence.RunStore.open(persistence.Engine.Sqlite, file).fold(f => fail(f.toString), identity)
    val s    = Session.open("uf-test", store = Some(db)).fold(e => fail(e), identity)
    // Commands are applied between cycles: each is awaited before the next is checked against the state.
    def await(p: RunState => Boolean) =
      val until = System.nanoTime() + 5_000_000_000L
      while !s.state.exists(p) && System.nanoTime() < until do Thread.sleep(10)
    Vector[(ClientCommand, RunState => Boolean)](
      ClientCommand.Reset("uf-test", 1.0, 0, Some("pid")) -> (_.controller.contains("pid")),
      ClientCommand.EnterPhase("Process")                 -> (_.phase.contains("Process")),
      ClientCommand.SetStation(Station.Auto)              -> (_.station == Station.Auto),
      ClientCommand.SetMode(Mode.Learn)                   -> (_.mode == Mode.Learn),
      ClientCommand.SetRecording(true)                    -> (_.recording),
      ClientCommand.Run(SpeedSetting.Unthrottled)         -> (_.running)).foreach { (c, done) =>
      assert(s.command(c) == Right(()), c)
      await(done)
    }
    // Learn's experiment runs 700 cycles, then identifies; two minutes bound a hang only.
    val deadline = System.nanoTime() + 120_000_000_000L
    while !s.state.exists(_.cycle > 800) && System.nanoTime() < deadline do Thread.sleep(50)
    assert(s.command(ClientCommand.Pause) == Right(()))
    assert(s.command(ClientCommand.SetRecording(false)) == Right(()))
    s.close()
    def rows(sql: String) = scala.util.Using.resource(persistence.RunStore.driver(persistence.Engine.Sqlite)
          .connect(persistence.RunStore.url(persistence.Engine.Sqlite, file), java.util.Properties())) { c =>
      scala.util.Using.resource(c.createStatement().executeQuery(sql)) { rs =>
        Iterator.continually(rs.next()).takeWhile(identity).map(_ => (String.valueOf(rs.getObject(1)), String.valueOf(rs.getObject(2)))).toVector
      }
    }
    assert(rows("SELECT controller_id, plant_model_id FROM run") == Vector(("pid", "uf-test")))
    val models = rows("SELECT controller_id, model_json FROM model")
    assert(models.size == 1 && models.forall(_._1 == "pid"), models.map(_._1))
    assert(models.forall(m => ujson.read(m._2).objOpt.isDefined), models)
  }

  "Recording" should "start and stop on command, and its run export as CSV" in {
    val dbSession = Session.open("uf-test", store = Some(persistence.RunStore.open(persistence.Engine.Sqlite,
      java.nio.file.Files.createTempDirectory("aiace-api").resolve("a.sqlite")).fold(f => fail(f.toString), identity)))
      .fold(e => fail(e), identity)
    assert(dbSession.state.exists(s => !s.recording && s.database.exists(_.startsWith("Sqlite"))))
    assert(dbSession.command(ClientCommand.SetRecording(true)) == Right(()))
    (1 to 3).foreach(_ => dbSession.command(ClientCommand.Step))
    val run = dbSession.state.toOption.flatMap(_.recordedRun).getOrElse(fail("no recorded run"))
    assert(dbSession.command(ClientCommand.SetRecording(false)) == Right(()))
    val csv = dbSession.csv(run)(java.nio.file.Files.readAllBytes).fold(e => fail(e), identity)
    assert(String(csv, "UTF-8").linesIterator.toVector.headOption.exists(_.startsWith("cycle,plant_time,P1,P1_transmitted")))
    assert(String(csv, "UTF-8").linesIterator.size == 4)
    dbSession.close()
  }

  it should "be refused without a database" in {
    assert(send(ClientCommand.SetRecording(true)).statusCode == 400)
    assert(get("/api/csv?run=1").statusCode == 404)
    assert(get("/api/runs").statusCode == 404)
    assert(get("/api/runs/1/series?names=P1").statusCode == 404)
  }

  "The recorded runs" should "be listed, and a run's variables read by cycle, its refusals named (AIACE F_0034)" in {
    val db  = persistence.RunStore.open(persistence.Engine.Sqlite,
      java.nio.file.Files.createTempDirectory("aiace-api").resolve("r.sqlite")).fold(f => fail(f.toString), identity)
    val own = Session.open("uf-test", store = Some(db)).fold(e => fail(e), identity)
    val srv = Api(own, "127.0.0.1", 0)
    srv.start()
    try
      assert(own.command(ClientCommand.SetRecording(true)) == Right(()))
      (1 to 3).foreach(_ => own.command(ClientCommand.Step))
      assert(own.command(ClientCommand.SetRecording(false)) == Right(()))
      val run = own.state.toOption.flatMap(_.recordedRun).getOrElse(fail("no recorded run"))
      def at(path: String) = client.send(HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:${srv.boundPort}$path"))
        .timeout(Patience).GET().build(), HttpResponse.BodyHandlers.ofString())
      val runs = read[Vector[RecordedRun]](at("/api/runs").body())
      assert(runs.map(r => (r.id, r.plantModel, r.cycles)) == Vector((run, "uf-test", 3L)))
      val series = read[RunSeries](at(s"/api/runs/$run/series?names=P1").body())
      assert(series.cycles == Vector(0L, 1L, 2L) && series.columns.map(_.column) == Vector("P1"))
      assert(series.columns.forall(_.values.forall(_.isDefined)))
      val tooMany = (1 to Api.MaxColumns + 1).map(i => s"P$i").mkString(",")
      Seq(s"/api/runs/$run/series", s"/api/runs/$run/series?names=", s"/api/runs/$run/series?names=$tooMany")
        .foreach(p => assert(at(p).statusCode == 400, p))
      Seq(s"/api/runs/${run + 1}/series?names=P1", s"/api/runs/$run/series?names=NOPE", "/api/runs/x/series?names=P1")
        .foreach(p => assert(at(p).statusCode == 404, p))
    finally
      srv.stop()
      own.close()
  }

  "A series request's names" should "be decoded, and refused when absent or too many (AIACE F_0034)" in {
    assert(Api.names(Some("names=FT2,FT2_sp,a%20b")) == Right(Vector("FT2", "FT2_sp", "a b")))
    assert(Api.names(Some("x=1&names=P1")) == Right(Vector("P1")))
    assert(Api.names(None).isLeft && Api.names(Some("names=")).isLeft && Api.names(Some("names=%ZZ")).isLeft)
  }

  "Export and import" should "hand out the run's state and take it back, refusing a document that is not one" in {
    val exported = get("/api/export")
    assert(exported.statusCode == 200 && ujson.read(exported.body())("format").num == 3)
    assert(exported.headers().firstValue("Content-Disposition").orElse("").contains("attachment"))
    val cycle = ujson.read(exported.body())("simulation")("cycle").num.toLong
    def postImport(body: String) = client.send(HttpRequest.newBuilder(uri("/api/import")).timeout(Duration.ofSeconds(5))
      .POST(HttpRequest.BodyPublishers.ofString(body)).build(), HttpResponse.BodyHandlers.ofString())
    assert(postImport(exported.body()).statusCode == 200)
    assert(eventually(_.cycle == cycle).cycle == cycle)
    val refused = postImport("""{"format": 4}""")
    assert(refused.statusCode == 400 && refused.body().contains("UnsupportedFormat"), refused.body())
    assert(postImport("not json").statusCode == 400)
  }

  "GET /api/stream" should "deliver the cycles as server-sent events" in {
    val pool  = Executors.newSingleThreadExecutor()
    val lines = client.send(HttpRequest.newBuilder(uri("/api/stream")).GET().build(), HttpResponse.BodyHandlers.ofLines())
    assert(lines.statusCode == 200)
    assert(lines.headers().firstValue("Content-Type").orElse("").startsWith("text/event-stream"))
    val first = pool.submit(() => lines.body().iterator().asScala
      .collect { case l if l.startsWith("data: ") => read[StreamMessage](l.drop(6)) }
      .find(_.cycles.nonEmpty))
    send(ClientCommand.Step)
    val message = first.get(5, TimeUnit.SECONDS)
    assert(message.exists(_.cycles.exists(_.pv.get("PT1").isDefined)), message)
    lines.body().close()
    pool.shutdownNow()
  }

  "A request body" should "be refused with 413 above its cap, read no further (AIACE F_0056)" in {
    val exportBytes = get("/api/export").body().getBytes("UTF-8").length
    info(s"measured: an export of this run is $exportBytes bytes; the import cap is ${Api.MaxImportBytes}")
    assert(Api.MaxImportBytes >= 100 * exportBytes)
    assert(post("x" * (Api.MaxCommandBytes + 1)).statusCode == 413)
    val big = client.send(HttpRequest.newBuilder(uri("/api/import")).timeout(Duration.ofSeconds(10))
      .POST(HttpRequest.BodyPublishers.ofString("x" * (Api.MaxImportBytes + 1))).build(), HttpResponse.BodyHandlers.ofString())
    assert(big.statusCode == 413)
  }

  "Every response" should "tell the browser not to guess its type (AIACE F_0056)" in {
    Seq("/", "/api/state", "/aiace-ui/nope.js", "/api/csv?run=x").foreach { path =>
      assert(get(path).headers().firstValue("X-Content-Type-Options").orElse("") == "nosniff", path)
    }
  }

  it should "refuse to be framed by another site (AIACE F_0110)" in {
    Seq("/", "/api/state", "/aiace-ui/nope.js", "/api/csv?run=x").foreach { path =>
      val h = get(path).headers()
      assert(h.firstValue("X-Frame-Options").orElse("") == "DENY", path)
      assert(h.firstValue("Content-Security-Policy").orElse("").contains("frame-ancestors 'none'"), path)
    }
  }

  it should "run no script but the server's own: no inline code, no javascript: link (AIACE F_0247)" in {
    Seq("/", "/api/state", "/aiace-ui/nope.js").foreach { path =>
      val policy = get(path).headers().firstValue("Content-Security-Policy").orElse("")
      assert(policy.split(';').map(_.trim).contains("script-src 'self'"), path)
    }
  }

  "A stream client's queue" should "stay bounded, dropping its oldest message (AIACE F_0056)" in {
    val q = Api.streamQueue()
    (1 to Api.MaxQueued + 5).foreach(i => Api.enqueue(q, s"m$i"))
    assert(q.size == Api.MaxQueued && q.peek() == "m6")
  }

  "The data contexts" should "refuse a request from another origin" in {
    assert(get("/api/state", "Origin" -> "http://evil.example").statusCode == 403)
    assert(get("/api/state", "Origin" -> s"http://localhost:${api.boundPort}").statusCode == 200)
  }

  "The host check" should "accept loopback names on the server's port only" in {
    assert(Api.allowed(Some("127.0.0.1:8080"), None, 8080))
    assert(Api.allowed(Some("localhost:8080"), Some("http://localhost:8080"), 8080))
    assert(!Api.allowed(Some("evil.example:8080"), None, 8080))     // DNS rebinding
    assert(!Api.allowed(Some("127.0.0.1:9999"), None, 8080))
    assert(!Api.allowed(None, None, 8080))
    assert(!Api.allowed(Some("127.0.0.1:8080"), Some("http://evil.example"), 8080))
  }

  it should "accept the port the host publishes the server on, when told one (AIACE F_0217)" in {
    assert(Api.allowed(Some("localhost:9090"), Some("http://localhost:9090"), 8080, publicPort = Some(9090)))
    assert(Api.allowed(Some("127.0.0.1:8080"), None, 8080, publicPort = Some(9090)))
    assert(!Api.allowed(Some("localhost:9090"), None, 8080))
    assert(!Api.allowed(Some("localhost:9091"), None, 8080, publicPort = Some(9090)))
  }

  "The remote check" should "admit only loopback peers unless the network is trusted (AIACE F_0217)" in {
    val lan      = java.net.InetSocketAddress(java.net.InetAddress.getByAddress(Array[Byte](10, 0, 0, 7)), 50000)
    val loopback = java.net.InetSocketAddress(java.net.InetAddress.getLoopbackAddress, 50000)
    val v6       = java.net.InetSocketAddress(java.net.InetAddress.getByName("::1"), 50000)
    assert(Api.admitted(loopback, trusted = false) && Api.admitted(v6, trusted = false))
    assert(!Api.admitted(lan, trusted = false))
    assert(Api.admitted(lan, trusted = true))
    assert(!Api.admitted(java.net.InetSocketAddress.createUnresolved("10.0.0.7", 50000), trusted = false))
  }

  "The host check" should "refuse what the browser says another site asked for, though it sends no Origin (AIACE F_0137)" in {
    // An <img src=".../api/stream"> on a foreign page: the right Host, no Origin - only Sec-Fetch-Site tells.
    assert(!Api.allowed(Some("127.0.0.1:8080"), None, 8080, Some("cross-site")))
    assert(!Api.allowed(Some("127.0.0.1:8080"), None, 8080, Some("same-site")))     // another port of this host
    assert(Api.allowed(Some("127.0.0.1:8080"), None, 8080, Some("same-origin")))
    assert(Api.allowed(Some("127.0.0.1:8080"), None, 8080, Some("none")))          // typed in the address bar
    assert(get("/api/state", "Sec-Fetch-Site" -> "cross-site").statusCode == 403)
    assert(get("/api/state", "Sec-Fetch-Site" -> "same-origin").statusCode == 200)
  }

  "Static paths" should "serve the page and the P&ID, and nothing outside the UI's resources" in {
    val page = get("/")
    assert(page.statusCode == 200 && page.headers().firstValue("Content-Type").orElse("").startsWith("text/html"))
    val diagram = client.send(HttpRequest.newBuilder(uri("/api/diagram")).GET().build(), HttpResponse.BodyHandlers.ofByteArray())
    assert(diagram.statusCode == 200 && diagram.body().length > 1000)
    assert(get("/plantmodel/uf-test.json").statusCode == 404)
    assert(Set(403, 404).contains(get("/aiace-ui/../plantmodel/uf-test.json").statusCode))
  }
