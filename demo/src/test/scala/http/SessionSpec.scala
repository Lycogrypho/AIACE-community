package it.grypho.scala.aiace
package http

import contract.*
import controller.pid.{PairUltimate, PidController, PidKind, PidModel}
import org.scalatest.flatspec.AnyFlatSpec
import protocol.{ClientCommand, Keep}
import simulation.{Fixtures, Settings, Simulation}

import SessionFixtures.*

class SessionSpec extends AnyFlatSpec:

  /** A session on a run of the PID with a setpoint, an operator MV and a parameter of each kind changed. */
  private def changed(): Session =
    val s = Session.open("uf-test").fold(e => fail(e), identity)
    ok(s, ClientCommand.Reset("uf-test", 1.0, 0L, Some("pid")))
    ok(s, ClientCommand.SetSetpoint("FT2", 0.6))
    ok(s, ClientCommand.SetManualMv("FCV2", 80))
    ok(s, ClientCommand.SetParameter("controller", "shift_cycles", ParameterValue.Integer(12)))
    ok(s, ClientCommand.SetParameter("plant", "a", ParameterValue.Real(4.0)))
    ok(s, ClientCommand.Step) // the commands are queued: a step applies them
    s

  /** A run of the PID at cycle 0 with sample time `ts`, its controller given a model of ultimate points (a relay's
   *  Learn) if `modelled`. */
  private def pidRun(ts: Double, modelled: Boolean): Simulation =
    val config = app.Controllers.ufTestPid
    val kind   = PidKind(config)
    val model  = PidModel(None, None, Vector.empty, config.pairs.map((cv, mv) => PairUltimate(cv, mv, 1.0, 10.0, 1)))
    val ctl = kind.bind(Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty) match
      case Right(c: PidController) => if modelled then c.withModel(model, None) else c
      case other                   => fail(other.toString)
    Simulation.start(Fixtures.kind, Fixtures.plant(), Some(ctl), Settings(ts = ts), controllerSchema = kind.parameters,
                     controllerId = Some("pid")).fold(f => fail(f.toString), identity)

  "A Reset" should "keep what it is asked to keep of the PID's run it replaces (AIACE F_0151, AIACE F_0203)" in {
    val s = changed()
    try
      ok(s, ClientCommand.Reset("uf-test", 1.0, 0L, Some("pid"), Keep.values.toSet))
      val r = state(s)
      assert(r.cycle == 0 && r.sp.get("FT2").contains(0.6) && r.manual.get("FCV2").contains(80.0), (r.sp, r.manual))
      assert(r.controllerParameters.integer("shift_cycles").contains(12L) && r.plantParameters.real("a").contains(4.0))
      assert(r.controllerParameters.real("ts").contains(1.0), "Ts is the Reset's own")
    finally s.close()
  }

  it should "start a new epoch, told by the state and the stream, as an import does (F_0020)" in {
    val s = changed()
    try
      val before = state(s).epoch
      assert(s.drain(10).epoch == before)
      ok(s, ClientCommand.Reset("uf-test", 1.0, 0L, Some("pid")))
      val reset = state(s).epoch
      assert(reset > before && s.drain(10).epoch == reset, (before, reset))
      val doc = s.exportDocument.fold(e => fail(e), identity)
      assert(s.importDocument(doc).isRight)
      assert(state(s).epoch > reset && s.drain(10).epoch == state(s).epoch)
    finally s.close()
  }

  it should "start the PID's run from the defaults where it is not asked to keep (AIACE F_0203)" in {
    val s = changed()
    try
      ok(s, ClientCommand.Reset("uf-test", 1.0, 0L, Some("pid"), Set(Keep.Setpoints)))
      val r = state(s)
      assert(r.sp.get("FT2").contains(0.6) && !r.manual.get("FCV2").contains(80.0))
      assert(r.controllerParameters.integer("shift_cycles").contains(20L) && r.plantParameters.real("a").contains(3.0))
      ok(s, ClientCommand.Reset("uf-test", 1.0, 0L, Some("pid")))
      assert(state(s).sp.byName.isEmpty, "a plain Reset keeps nothing")
    finally s.close()
  }

  it should "refuse, with its reason, a kept value the new run cannot take, and keep the PID's parameters for it only (AIACE F_0203)" in {
    val s = changed()
    try
      ok(s, ClientCommand.Reset("uf-test", 1.0, 0L, None, Keep.values.toSet))
      val said = s.drain(200).events
      assert(state(s).sp.byName.isEmpty && said.exists(e => e.is(EventKind.Refused) && e.message.contains("FT2")), said)
      assert(!said.exists(e => e.is(EventKind.Parameter) && e.message.contains("shift_cycles")), said)
      assert(state(s).plantParameters.real("a").contains(4.0), "the plant model's parameters need only the same plant model")
    finally s.close()
  }

  it should "keep the PID's model for the same kind and Ts, and say why it does not otherwise (AIACE F_0152, AIACE F_0203)" in {
    val (kept, said) = Session.carry(Some(pidRun(1.0, modelled = true)), pidRun(1.0, modelled = false), Set(Keep.Model))
    assert(kept.controller.exists(_.hasModel) && said.exists(_.is(EventKind.Import)), said)
    val (other, why) = Session.carry(Some(pidRun(1.0, modelled = true)), pidRun(2.0, modelled = false), Set(Keep.Model))
    assert(!other.controller.exists(_.hasModel) && why.exists(e => e.is(EventKind.Refused) && e.message.contains("Ts")), why)
    val (_, none) = Session.carry(Some(pidRun(1.0, modelled = false)), pidRun(1.0, modelled = false), Set(Keep.Model))
    assert(none.isEmpty, "no model, nothing to say")
  }

  "An uploaded scenario" should "be played on the PID when it fits the run, and refused with its reasons otherwise (AIACE F_0152, AIACE F_0203)" in {
    val s = changed()
    try
      assert(s.playUploaded(learn).isRight)
      ok(s, ClientCommand.Step)
      assert(state(s).mode == Mode.Learn, "the controller has no model yet: Learn applied")
      val bad = s.playUploaded(learn.replace("\"mode\": \"Learn\"", "\"sp\": {\"XX\": 1}"))
      assert(bad.left.exists(_.contains("no sp named XX")), bad)
      assert(s.playUploaded("not json").isLeft)
    finally s.close()
  }

  "The scenario library" should "save an uploaded scenario under its file's name, list it and play it on a later PID run (AIACE F_0153, AIACE F_0203)" in
    withLibrary { (s, lib) =>
      assert(s.playUploaded(learn, save = Some("my day.json")).isRight)
      assert(lib.names == Vector("my-day"))
      assert(s.drain(10).events.exists(e => e.is(EventKind.ScenarioLibrary) && e.message.contains("my-day")))
      ok(s, ClientCommand.Reset("uf-test", 1.0, 0L, Some("pid")))
      assert(state(s).library == Vector(protocol.LibraryScenario("my-day", None)), state(s).library)
      ok(s, ClientCommand.PlayLibraryScenario("my-day"))
      ok(s, ClientCommand.Step)
      assert(state(s).mode == Mode.Learn)
    }

  "The scenario library" should "list greyed, with its reason, a scenario that no longer fits the run, and refuse to play it" in
    withLibrary { (s, lib) =>
      assert(lib.save("odd", learn.replace("\"mode\": \"Learn\"", "\"sp\": {\"XX\": 1}")).isRight)
      val listed = state(s).library
      assert(listed.size == 1 && listed.head.refused.exists(_.contains("no sp named XX")), listed)
      assert(s.command(ClientCommand.PlayLibraryScenario("odd")).isLeft)
    }

  it should "delete a scenario, and refuse names that are not plain file names" in
    withLibrary { (s, lib) =>
      assert(lib.save("gone", learn).isRight)
      ok(s, ClientCommand.DeleteLibraryScenario("gone"))
      assert(lib.names.isEmpty && state(s).library.isEmpty)
      assert(s.command(ClientCommand.DeleteLibraryScenario("gone")).isLeft, "nothing left to delete")
      assert(s.command(ClientCommand.PlayLibraryScenario("../aiace")).isLeft)
      assert(s.playUploaded(learn, save = Some("...json")).isLeft, "no name left: refused before playing")
    }

  it should "be absent from a session without one" in {
    val s = Session.open("uf-test").fold(e => fail(e), identity)
    try
      assert(state(s).library.isEmpty)
      assert(s.command(ClientCommand.PlayLibraryScenario("x")).left.exists(_.contains("no scenario library")))
      assert(s.playUploaded(learn, save = Some("x.json")).left.exists(_.contains("no scenario library")))
    finally s.close()
  }
