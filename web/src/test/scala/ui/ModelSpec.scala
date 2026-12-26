package it.grypho.scala.aiace
package ui

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

import Fixtures.*

class ModelSpec extends AnyFlatSpec:

  "The page state" should "tell autotuning's progress, the scenario playing, and whether the model is ready (AIACE F_0069)" in {
    val started = Event(EventSource.Controller, "autotune-started", "autotuning: at most 300 closed-loop simulations", ujson.Null)
    val done    = Event(EventSource.Controller, "autotune-done", "best tuning found (300 evaluations): J 1.39 -> 0.13, applied", ujson.Null)
    val playing = Event(EventSource.Scenario, "scenario", "nominal-day playing from cycle 90, stops at cycle 28890", ujson.Null)
    val s0 = PageState.empty.withRun(runState())
    assert(s0.autotuning.isEmpty && s0.scenarioPlaying.isEmpty && s0.modelReady.isEmpty)
    val s1 = s0.fold(message(Vector.empty, Vector(started, playing)))
    assert(s1.autotuning.exists(_.startsWith("running")), s1.autotuning)
    assert(s1.scenarioPlaying.exists(_.contains("nominal-day playing from cycle 90")))
    val s2 = s1.fold(message(Vector.empty, Vector(done)))
    assert(s2.autotuning.exists(_.contains("J 1.39 -> 0.13")), s2.autotuning)
    val learning = cycle(1).copy(status = Some(ControllerStatus("exciting", None, "", ready = false)))
    assert(s2.fold(message(Vector(learning))).modelReady.contains(false))
  }

  it should "read a CV's value and its error beside the setpoint, or its margin to a limit (AIACE F_0150)" in {
    val s0 = PageState.empty.withRun(runState())
    assert(s0.reading("FT2") == CvReading(None, None, limit = false), "nothing before a cycle")
    // The fixture's cycle: FT2 transmitted 0.52, its setpoint 0.6.
    val r = s0.fold(message(Vector(cycle(0)))).reading("FT2")
    assert(r.value.contains(0.52) && r.error.contains(0.6 - 0.52) && !r.violated, r)
    val limit = runState().copy(cvs = Vector(CvDescriptor("FT2", "m3/h", ValueRange(0, 2), CvKind.UpperLimit, Map("FT2" -> 1.0))))
    val margin = PageState.empty.withRun(limit).fold(message(Vector(cycle(0).copy(sp = Values.of("FT2" -> 0.5))))).reading("FT2")
    assert(margin.limit && margin.error.contains(0.5 - 0.52) && margin.violated, margin)
  }

  it should "read a within CV's margin to the nearer limit of its band, negative outside it (AIACE F_0162)" in {
    val band = runState().copy(cvs = Vector(CvDescriptor("FT2", "m3/h", ValueRange(0, 2), CvKind.Within, Map("FT2" -> 1.0))))
    def at(lo: Double, hi: Double) =
      PageState.empty.withRun(band).fold(message(Vector(cycle(0).copy(sp = Values.of("FT2.lower" -> lo, "FT2.upper" -> hi))))).reading("FT2")
    // FT2 transmitted 0.52.
    val inside = at(0.4, 0.6)
    assert(inside.limit && inside.error.exists(e => math.abs(e - 0.08) < 1e-12) && !inside.violated, inside)
    val above = at(0.4, 0.5)
    assert(above.error.exists(e => math.abs(e + 0.02) < 1e-12) && above.violated, above)
    val below = at(0.55, 0.6)
    assert(below.error.exists(e => math.abs(e + 0.03) < 1e-12) && below.violated, below)
    val half = PageState.empty.withRun(band).fold(message(Vector(cycle(0).copy(sp = Values.of("FT2.lower" -> 0.4))))).reading("FT2")
    assert(half.error.isEmpty, half)
  }

  it should "stop telling a scenario playing once its end is told, until another starts (AIACE F_0145)" in {
    val playing = Event.of(EventSource.Scenario, EventKind.Scenario, "nominal-day playing from cycle 90")
    val ended   = Event.of(EventSource.Scenario, EventKind.ScenarioEnded, "nominal-day ended at cycle 200: the run is paused")
    val again   = Event.of(EventSource.Scenario, EventKind.Scenario, "tuning-test playing from cycle 210")
    val s1 = PageState.empty.fold(message(Vector.empty, Vector(playing, ended)))
    assert(s1.scenarioPlaying.isEmpty, s1.scenarioPlaying)
    assert(s1.fold(message(Vector.empty, Vector(again))).scenarioPlaying.exists(_.contains("tuning-test")))
  }

  it should "keep a window of the last 600 cycles" in {
    val s = (0L until 700L).grouped(100).foldLeft(PageState.empty.withRun(runState()))((st, ks) => st.fold(message(ks.map(cycle(_)).toVector)))
    assert(s.window.size == PageState.Window)
    assert(s.window.headOption.map(_.cycle).contains(100L) && s.window.lastOption.map(_.cycle).contains(699L))
  }

  it should "take the run status and count skipped cycles from the stream" in {
    val s = PageState.empty.withRun(runState()).fold(message(Vector(cycle(0)), skipped = 3)).fold(message(Vector(cycle(1)), skipped = 2))
    assert(s.running && s.skipped == 5)
  }

  it should "keep the latest events, the cycles' own included" in {
    val e  = Event(EventSource.User, "phase", "Process", ujson.Null)
    val ce = Event(EventSource.PlantModel, "alarm", "membrane_break raised", ujson.Null)
    val s  = PageState.empty.fold(message(Vector(cycle(0).copy(events = Vector(ce))), Vector(e)))
    assert(s.events.map(_.kind) == Vector("phase", "alarm"))
    val many = (1 to 80).foldLeft(s)((st, _) => st.fold(message(Vector.empty, Vector(e))))
    assert(many.events.size == PageState.Events)
  }

  it should "clear the window when a reset starts the run again" in {
    val s = PageState.empty.withRun(runState(cycle = 50)).fold(message(Vector(cycle(50), cycle(51))))
    assert(s.withRun(runState(cycle = 0)).window.isEmpty)
    assert(s.withRun(runState(cycle = 52)).window.size == 2)
    assert(s.withRun(runState(cycle = 51)).window.size == 2, "a state older than the stream is no reset")
  }

  it should "count the cycles not drawn again from a reset (AIACE F_0074: 29 million, counted across resets)" in {
    val s = PageState.empty.withRun(runState(cycle = 50)).fold(message(Vector(cycle(50), cycle(51)), skipped = 7))
    assert(s.withRun(runState(cycle = 0)).skipped == 0)
    assert(s.withRun(runState(cycle = 52)).skipped == 7, "the same run keeps its count")
  }

  it should "name the raised alarms of the latest cycle" in {
    assert(PageState.empty.fold(message(Vector(cycle(0, alarm = true)))).raisedAlarms == Vector("membrane_break"))
    assert(PageState.empty.fold(message(Vector(cycle(0)))).raisedAlarms.isEmpty)
  }
