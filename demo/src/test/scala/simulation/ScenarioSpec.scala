package it.grypho.scala.aiace
package simulation

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

import Command.*
import Fixtures.*
import ParameterTarget.{Controller as Ctl, Plant}
import ScenarioFailure.*

class ScenarioSpec extends AnyFlatSpec:

  private val schema = ParameterSchema(Vector(
    ParameterSpec("w_FT1", "", ParameterKind.Real(0.01, 10), ParameterValue.Real(0.2), "weight"),
    ParameterSpec("Np", "", ParameterKind.Integer(10, 50), ParameterValue.Integer(20), "horizon")))
  private val ctl     = FixedController(Values.of("P1" -> 68.0, "FCV1" -> 67.0, "FCV2" -> 80.0))
  private val context = Scenario.Context(Fixtures.kind, ctl.cvs, schema)

  private def json(events: String, extra: String = "") =
    s"""{ "format": 1, "name": "t", "description": "d"$extra, "events": [ $events ] }"""
  private def load(events: String, extra: String = "") = Scenario.load(json(events, extra), context)
  private def scenario(events: String) = load(events).fold(f => fail(f.mkString("; ")), identity)
  private def failures(events: String, extra: String = "") = load(events, extra).fold(identity, s => fail(s"loaded $s"))

  private val every =
    """{"at": 0, "phase": "Process"}, {"at": 0, "mode": "Learn"}, {"at": 2, "station": "Auto"},
      |{"at": 3, "sp": {"FT2": 0.6}}, {"at": 4, "mv": {"FCV2": 80}},
      |{"at": 5, "parameter": {"controller.w_FT1": 0.5, "controller.Np": 30, "plant.accel": 4}},
      |{"at": 6, "offset": {"FT2": -0.05}}, {"at": 8, "stop": true}""".stripMargin

  "A scenario" should "load every event kind, and give each cycle its commands in order" in {
    val s = scenario(every)
    assert(s.due(0) == Vector(EnterPhase("Process"), SetMode(Mode.Learn)))
    assert(s.due(1).isEmpty)
    assert(s.due(5).toSet == Set(SetParameter(Ctl, "w_FT1", ParameterValue.Real(0.5)),
                                 SetParameter(Ctl, "Np", ParameterValue.Integer(30)),
                                 SetParameter(Plant, "accel", ParameterValue.Real(4))))
    assert(s.due(6) == Vector(SetOffset("FT2", -0.05)))
    assert(s.stopAt.contains(8L))
  }

  it should "be refused for an unknown kind, or an event of two kinds or none" in {
    assert(failures("""{"at": 1, "teleport": 1}""") == Vector(UnknownKind(0, "teleport")))
    assert(failures("""{"at": 1, "mode": "Learn", "station": "Auto"}""").exists(_.isInstanceOf[EventShape]))
    assert(failures("""{"at": 1}""").exists(_.isInstanceOf[EventShape]))
  }

  it should "be refused for a name the plant model or the controller does not have" in {
    assert(failures("""{"at": 1, "mv": {"FCV9": 1}}""") == Vector(UnknownName(0, "mv", "FCV9")))
    assert(failures("""{"at": 1, "phase": "Wash"}""") == Vector(UnknownName(0, "phase", "Wash")))
    assert(failures("""{"at": 1, "sp": {"PT1": 1}}""") == Vector(UnknownName(0, "sp", "PT1")))
    assert(failures("""{"at": 1, "offset": {"FCV2": 1}}""") == Vector(UnknownName(0, "offset", "FCV2")))
    assert(failures("""{"at": 1, "parameter": {"pump.x": 1}}""") == Vector(UnknownName(0, "parameter", "pump.x")))
    assert(failures("""{"at": 1, "parameter": {"controller.zz": 1}}""") == Vector(UnknownName(0, "parameter", "controller.zz")))
  }

  it should "be refused for a value the variable or parameter does not admit" in {
    assert(failures("""{"at": 1, "mv": {"FCV2": 120}}""") == Vector(OutOfRange(0, "FCV2", 120)))
    assert(failures("""{"at": 1, "sp": {"FT2": 3}}""") == Vector(OutOfRange(0, "FT2", 3)))
    assert(failures("""{"at": 1, "mode": "Dream"}""").exists(_.isInstanceOf[BadValue]))
    assert(failures("""{"at": 1, "parameter": {"plant.LpA": -1}}""") ==
      Vector(Parameter(0, ParameterFailure.OutOfRange("LpA", -1, 0.1, 10))))
    assert(failures("""{"at": 1, "parameter": {"controller.Np": 30.5}}""").exists(_.isInstanceOf[Parameter]))
  }

  it should "be refused for events out of order, or a cycle that is no cycle" in {
    assert(failures("""{"at": 5, "mode": "Learn"}, {"at": 3, "mode": "Control"}""") == Vector(OutOfOrder(1)))
    assert(failures("""{"at": -1, "mode": "Learn"}""").exists(_.isInstanceOf[EventShape]))
    assert(failures("""{"at": 1.5, "mode": "Learn"}""").exists(_.isInstanceOf[EventShape]))
  }

  it should "be refused for an unknown key or format, and report every fault at once" in {
    assert(failures("""{"at": 1, "mode": "Learn"}""", """, "author": "x"""").exists {
      case Malformed(d) => d.contains("author")
      case _            => false
    })
    assert(Scenario.load(json("").replace("\"format\": 1", "\"format\": 2"), context) == Left(Vector(UnsupportedFormat(2))))
    assert(failures("""{"at": 1, "mv": {"FCV9": 1}}, {"at": 2, "phase": "Wash"}""") ==
      Vector(UnknownName(0, "mv", "FCV9"), UnknownName(1, "phase", "Wash")))
  }

  "Playing a scenario" should "apply each event before its cycle, with the scenario as source, until stop" in {
    val s = scenario("""{"at": 0, "phase": "Process"}, {"at": 2, "station": "Auto"}, {"at": 3, "sp": {"FT2": 0.6}},
                       |{"at": 5, "parameter": {"controller.w_FT1": 0.5}}, {"at": 8, "stop": true}""".stripMargin)
    val played = Scenario.play(simulation(controller = Some(ctl), controllerSchema = schema), s, 100)
      .fold(f => fail(f.toString), identity)
    assert(played.cycles.size == 8 && played.stopped)
    assert(played.events.map((c, e) => (c, e.kind)) == Vector((0L, "phase"), (2L, "station"), (3L, "setpoint"), (5L, "parameter")))
    assert(played.events.forall(_._2.source == EventSource.Scenario))
    val seen = played.simulation.controller.collect { case f: FixedController => f.seen }.getOrElse(Vector.empty)
    assert(seen.drop(3).forall(_.sp.get("FT2").contains(0.6)) && seen.take(3).forall(_.sp.get("FT2").isEmpty))
    assert(seen.drop(5).forall(_.parameters.real("w_FT1").contains(0.5)))
    assert(played.simulation.station == Station.Auto)
  }

  it should "record a refused event and go on: a live action may have changed what the script assumed" in {
    val s = scenario("""{"at": 0, "station": "Auto"}""")   // Start holds Manual
    val played = Scenario.play(simulation(controller = Some(ctl)), s, 5).fold(f => fail(f.toString), identity)
    assert(played.cycles.size == 5 && !played.stopped)
    assert(played.events.map(_._2.kind) == Vector("refused"))
  }

  it should "change a plant model parameter during the run" in {
    val base = """{"at": 0, "phase": "Process"}, {"at": 0, "mv": {"FCV2": 100}}"""
    def endPt1(events: String) =
      Scenario.play(simulation(), scenario(events), 60).toOption.flatMap(_.cycles.lastOption).flatMap(_.pv.get("PT1"))
    val same    = endPt1(base)
    val changed = endPt1(base + """, {"at": 30, "parameter": {"plant.LpA": 2}}""")
    assert(same.isDefined && changed.isDefined && same != changed, (same, changed))
  }

  "The runner" should "play a loaded scenario, and pause at its stop" in {
    val events = Vector.newBuilder[Event]
    val runner = Runner(simulation(), FakeClock(), Runner.Listener(_ => (), events += _, _ => ()))
    runner.load(scenario("""{"at": 0, "phase": "Process"}, {"at": 4, "stop": true}"""))
    runner.speed = Speed.Unthrottled
    (1 to 6).foreach(_ => runner.iterate())
    assert(runner.current.cycle == 4)
    assert(runner.speed == Speed.Paused)
    assert(events.result().map(e => (e.source, e.kind)).contains((EventSource.Scenario, "phase")))
    val ended = events.result().filter(_.is(EventKind.ScenarioEnded))
    assert(ended.size == 1 && ended.forall(_.message.contains("ended at cycle 4")), ended)
  }

  it should "say a scenario ended when another replaces it (AIACE F_0145)" in {
    val events = Vector.newBuilder[Event]
    val runner = Runner(simulation(), FakeClock(), Runner.Listener(_ => (), events += _, _ => ()))
    runner.load(scenario("""{"at": 0, "phase": "Process"}, {"at": 40, "stop": true}"""))
    runner.load(scenario("""{"at": 0, "phase": "Process"}"""))
    val kinds = events.result().filter(_.source == EventSource.Scenario).map(_.kind)
    assert(kinds == Vector("scenario", "scenario-ended", "scenario"), kinds)
  }

  it should "count a scenario's cycles from the cycle it was loaded at, and say it is playing (AIACE F_0067)" in {
    val events = Vector.newBuilder[Event]
    val runner = Runner(simulation(), FakeClock(), Runner.Listener(_ => (), events += _, _ => ()))
    runner.speed = Speed.Unthrottled
    (1 to 10).foreach(_ => runner.iterate())
    runner.speed = Speed.Paused
    assert(runner.current.cycle == 10 && runner.current.phase.contains("Start"))
    runner.load(scenario("""{"at": 0, "phase": "Process"}, {"at": 4, "stop": true}"""))
    runner.speed = Speed.Unthrottled
    (1 to 6).foreach(_ => runner.iterate())
    assert(runner.current.phase.contains("Process"), "its cycle 0 is the run's cycle 10")
    assert(runner.current.cycle == 14 && runner.speed == Speed.Paused)
    val playing = events.result().find(_.kind == "scenario")
    assert(playing.exists(e => e.source == EventSource.Scenario && e.message.contains("from cycle 10") && e.message.contains("14")), playing)
  }

  "Playing a scenario headless" should "count its cycles from the simulation's (AIACE F_0067)" in {
    val later = runCycles(simulation(), 7)._1
    val played = Scenario.play(later, scenario("""{"at": 0, "phase": "Process"}, {"at": 3, "stop": true}"""), 20)
      .fold(f => fail(f.toString), identity)
    assert(played.stopped && played.simulation.cycle == 10 && played.simulation.phase.contains("Process"))
    assert(played.events.headOption.map(_._1).contains(7L), "events keep the run's own cycle")
  }

  "A guarded event" should "load its commands guarded, and be refused on a stop or with another guard (AIACE F_0152)" in {
    assert(scenario("""{"at": 0, "mode": "Learn", "unless": "model"}""").due(0) == Vector(UnlessModel(SetMode(Mode.Learn))))
    assert(failures("""{"at": 4, "stop": true, "unless": "model"}""").exists(_.isInstanceOf[BadValue]))
    assert(failures("""{"at": 0, "mode": "Learn", "unless": "tuning"}""").exists(_.isInstanceOf[BadValue]))
  }

  it should "be skipped, saying so, when the controller has a model, and applied when it has none" in {
    val s = scenario("""{"at": 0, "mode": "Learn", "unless": "model"}""")
    def kinds(c: FixedController) =
      Scenario.play(simulation(controller = Some(c)), s, 2).fold(f => fail(f.toString), identity).events.map(_._2.kind)
    assert(kinds(ctl.copy(modelled = true)) == Vector(EventKind.ScenarioSkipped.wire))
    assert(kinds(ctl) == Vector(EventKind.Mode.wire))
  }

  "A scenario's size" should "be bounded: at most MaxEvents events, no cycle beyond MaxCycle (AIACE F_0152)" in {
    val many = Vector.fill(Scenario.MaxEvents + 1)("""{"at": 1, "phase": "Process"}""").mkString(", ")
    assert(failures(many).exists { case Malformed(d) => d.contains("at most"); case _ => false })
    assert(failures(s"""{"at": ${Scenario.MaxCycle + 1}, "phase": "Process"}""").exists(_.isInstanceOf[EventShape]))
  }

  "A scenario's refusal" should "read as words, not as failure values (AIACE F_0067)" in {
    val text = failures("""{"at": 0, "sp": {"XX": 1}}""").map(Scenario.describe)
    assert(text.exists(t => t.contains("event 1") && t.contains("no sp named XX")), text)
  }
