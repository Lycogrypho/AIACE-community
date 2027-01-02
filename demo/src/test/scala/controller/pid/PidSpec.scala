package it.grypho.scala.aiace
package controller
package pid

import contract.*
import it.grypho.scala.leonardo.control.{Fopdt, fopdtStep}
import org.scalatest.flatspec.AnyFlatSpec
import plantmodel.PlantModels
import simulation.{Command, Cycle, Export, Fixtures, ParameterTarget, Settings, Simulation}

/** The multivariable PID on `uf-test`: driven on the plant model itself, as a user would - tests may, the
 *  import seam guards main code only. */
class PidSpec extends AnyFlatSpec:

  private val config = app.Controllers.ufTestPid
  private val kind   = PidKind(config)

  private def cv(c: Cycle, name: String): Double =
    config.cvs.find(_.name == name).flatMap(_.value(c.pv)).getOrElse(Double.NaN)
  private def mv(c: Cycle, name: String): Double = c.applied.get(name).getOrElse(Double.NaN)
  private def proposed(c: Cycle, name: String): Double = c.proposed.get(name).getOrElse(Double.NaN)
  private def events(cs: Vector[Cycle], kind: String): Vector[Event] = cs.flatMap(_.events).filter(_.kind == kind)
  private def run(s: Simulation, commands: Command*): Simulation = commands.foldLeft(s)(Fixtures.command)
  private def parameter(name: String, v: ParameterValue) = Command.SetParameter(ParameterTarget.Controller, name, v)

  /** A PID bound to `uf-test` in Process, Auto, Control, with no model. */
  private def bound(settings: Settings = Settings(), pid: PidKind = kind): Simulation =
    val ctl = pid.bind(Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty).fold(f => fail(f.toString), identity)
    val s0  = Simulation.start(Fixtures.kind, Fixtures.plant(), Some(ctl), settings, controllerSchema = pid.parameters,
                               controllerId = Some("pid")).fold(f => fail(f.toString), identity)
    run(s0, Command.EnterPhase("Process"), Command.SetStation(Station.Auto))

  /** Learn's 700 cycles, then 200 of Control at the default setpoints. */
  private lazy val learnRun: (Simulation, Vector[Cycle]) =
    val (s, cycles) = Fixtures.runCycles(run(bound(), Command.SetMode(Mode.Learn)), 700)
    (Fixtures.runCycles(run(s, Command.SetMode(Mode.Control)), 200)._1, cycles)
  private def learnt: Simulation          = learnRun._1
  private def learning: Vector[Cycle]     = learnRun._2

  private def controller(s: Simulation): PidController = s.controller match
    case Some(c: PidController) => c
    case other                  => fail(s"not a PID: $other")

  "The PID" should "learn uf-test with the shared experiment, measure its pairing, and track the Quickstart's FT2 step" in {
    val identified = events(learning, "model-identified")
    assert(identified.size == 1, learning.flatMap(_.events))
    val m      = controller(learnt).model.getOrElse(fail("no model"))
    val check  = PidModel.pairing(m.gain.getOrElse(fail("no gain")), config).fold(why => fail(why), identity).getOrElse(fail("no check"))
    val paired = check._1.forall(_ > 0.5) && check._2 > 0
    assert(paired, check)
    val (_, after) = Fixtures.runCycles(run(learnt, Command.SetSetpoint("FT2", 0.6)), 150)
    val tail       = after.takeRight(20)
    val tracked    = tail.forall(c => math.abs(cv(c, "FT2") - 0.6) < 0.005 && math.abs(cv(c, "FT1") - 4.0) < 0.02)
    assert(tracked, tail.map(c => (cv(c, "FT2"), cv(c, "FT1"))))
    // The pump's valve-position loop brought FCV2 back towards its target once FT2 was reached.
    val midRanged = math.abs(mv(after.last, "FCV2") - 85.0) < 2.0
    assert(midRanged, mv(after.last, "FCV2"))
  }

  it should "track the Quickstart's FT2 step on the tuning autotuning applies after Learn, as the page runs it" in {
    // The page's session autotunes from the cycle the model is identified on, Learn going on meanwhile.
    val learning = run(bound(), Command.SetMode(Mode.Learn))
    val at       = Fixtures.runCycles(learning, 700)._2.indexWhere(_.events.exists(_.kind == "model-identified"))
    assert(at >= 0)
    val s      = Fixtures.runCycles(learning, at + 1)._1
    val script = app.Tuning.shipped(s).fold(why => fail(why), identity)
    val values = s.controllerParameters
    val ctl    = controller(s)
    val tuned  = ctl.autotune(values, script, 0.0, 0L, ctl.autotuneSettings(values)).fold(why => fail(why), identity)
    // Applied only when better, as the page's session does.
    val chosen = if tuned.after < tuned.before then tuned.values.byName.toVector else Vector.empty
    info(s"identified at ${at + 1}; J ${tuned.before} -> ${tuned.after} in ${tuned.evaluations}; applied $chosen")
    val learnt      = Fixtures.runCycles(s, 700 - at - 1)._1
    val controlling = chosen.foldLeft(run(learnt, Command.SetMode(Mode.Control)))((sim, p) => Fixtures.command(sim, parameter(p._1, p._2)))
    val settled     = Fixtures.runCycles(controlling, 200)._1
    val (_, after)  = Fixtures.runCycles(run(settled, Command.SetSetpoint("FT2", 0.6)), 300)
    val tail    = after.takeRight(50)
    val tracked = tail.forall(c => math.abs(cv(c, "FT2") - 0.6) < 0.005 && math.abs(cv(c, "FT1") - 4.0) < 0.02)
    assert(tracked, (chosen, tail.takeRight(6).map(c => (cv(c, "FT2"), cv(c, "FT1"), mv(c, "FCV2")))))
  }

  it should "switch Manual -> Auto bumplessly: its proposal goes on from the MVs the operator applied" in {
    val (manual, inManual) = Fixtures.runCycles(run(learnt, Command.SetStation(Station.Manual), Command.SetManualMv("FCV2", 80)), 60)
    val tracking = inManual.forall(_.status.exists(_.phase == PidController.Tracking))
    assert(tracking, inManual.last.status)
    val (_, first) = Fixtures.runCycles(run(manual, Command.SetStation(Station.Auto)), 1)
    val jumps = config.mvs.map(n => math.abs(proposed(first.head, n) - proposed(inManual.last, n)))
    val bumpless = jumps.forall(_ < 0.5)
    assert(bumpless, jumps)
  }

  it should "leave an MV in manual to the operator, its loops tracking it, the others controlling, and take it back bumplessly" in {
    val (held, cs) = Fixtures.runCycles(run(learnt, Command.SetMvStation("FCV2", Station.Manual), Command.SetManualMv("FCV2", 80)), 150)
    val tail = cs.takeRight(20)
    val operator = tail.forall(c => math.abs(mv(c, "FCV2") - 80) < 1e-9)
    assert(operator, tail.map(c => (mv(c, "FCV2"), proposed(c, "FCV2"))))
    // FT1's loop goes on; the pump's valve-position loop, whose valve is the operator's, holds the pump.
    val ft1 = tail.forall(c => math.abs(cv(c, "FT1") - 4.0) < 0.02)
    assert(ft1, tail.map(cv(_, "FT1")))
    val pump = tail.map(mv(_, "P1"))
    assert(pump.max - pump.min < 0.5, pump)
    assert(tail.last.status.exists(s => s.phase == PidController.Controlling && s.message.contains("manual: FCV2")), tail.last.status)
    // Bumpless as from global Manual: the first proposal back in Auto goes on from the last one in manual.
    val (_, first) = Fixtures.runCycles(run(held, Command.SetMvStation("FCV2", Station.Auto)), 1)
    val jump = math.abs(proposed(first.head, "FCV2") - proposed(tail.last, "FCV2"))
    assert(jump < 0.5, jump)
  }

  it should "refuse to Learn with an MV in manual, saying which" in {
    val (_, cs) = Fixtures.runCycles(run(bound(), Command.SetMvStation("P1", Station.Manual), Command.SetMode(Mode.Learn)), 10)
    val refused = cs.forall(c => c.proposed == c.applied && c.status.exists(_.message.contains("P1")))
    assert(refused, cs.last.status)
  }

  it should "not wind up behind a saturated MV, and leave the limit as soon as the setpoint is reachable" in {
    val (high, saturating) = Fixtures.runCycles(run(learnt, Command.SetSetpoint("FT2", 1.2)), 200)
    assert(events(saturating, "loop-saturated").nonEmpty)
    assert(mv(saturating.last, "FCV2") > 99.9)
    val (_, back) = Fixtures.runCycles(run(high, Command.SetSetpoint("FT2", 0.5)), 300)
    val leaves  = back.take(10).exists(c => mv(c, "FCV2") < 99.0)
    assert(leaves, back.take(10).map(mv(_, "FCV2")))
    val settled = math.abs(cv(back.last, "FT2") - 0.5) < 0.01
    assert(settled, cv(back.last, "FT2"))
  }

  it should "let dP's limit override the pump, and hand the pump back when the limit is raised" in {
    val p1 = mv(Fixtures.runCycles(learnt, 1)._2.head, "P1")
    val (limited, overriding) = Fixtures.runCycles(run(learnt, Command.SetSetpoint("dP", 0.45)), 200)
    // Not at every turn the selector takes at the limit (it chattered every cycle or two): the first approach may
    // undershoot past the release margin once, then the override holds - active at the end.
    val overrideEvents = overriding.flatMap(_.events).filter(_.kind.startsWith("override-"))
    val steady = events(overriding, "override-active").size <= 2 && overrideEvents.lastOption.exists(_.kind == "override-active")
    assert(steady && overrideEvents.exists(_.message.startsWith("dP")), overriding.flatMap(_.events))
    val held = overriding.takeRight(20).forall(c => cv(c, "dP") < 0.46) && mv(overriding.last, "P1") < p1
    assert(held, overriding.takeRight(20).map(c => (cv(c, "dP"), mv(c, "P1"))))
    val (_, released) = Fixtures.runCycles(run(limited, Command.SetSetpoint("dP", 1.8)), 300)
    assert(events(released, "override-released").nonEmpty, released.flatMap(_.events))
    val back = math.abs(cv(released.last, "FT2") - 0.5) < 0.01
    assert(back, cv(released.last, "FT2"))
  }

  it should "meet a setpoint through a dead-band, settled rather than cycling against it" in {
    val pid = controller(learnt)
    val banded = pid.copy(mvs = pid.mvs.map(d => if d.name == "FCV2" then d.copy(deadBand = 0.5) else d))
    val (_, cs) = Fixtures.runCycles(run(learnt.withController(banded), Command.SetSetpoint("FT2", 0.52)), 300)
    val moves = cs.map(c => math.abs(proposed(c, "FCV2") - mv(c, "FCV2")))
    assert(moves.forall(m => m == 0.0 || m >= 0.5), moves.filter(m => m > 0 && m < 0.5).take(5))
    val late = moves.takeRight(100).count(_ > 0)
    info(f"measured: FT2 ${cv(cs.last, "FT2")}%.4f for 0.52; ${moves.count(_ > 0)} FCV2 moves, $late in the last 100 cycles")
    val met = math.abs(cv(cs.last, "FT2") - 0.52) < 0.01
    assert(met, cv(cs.last, "FT2"))
    // Settled, not cycling against the dead-band.
    assert(late <= 5, moves.takeRight(100))
  }

  it should "take new ranges, its model kept and its quality re-expressed" in {
    val pid = controller(learnt)
    val c1  = pid.withRanges(Map("P1" -> ValueRange(0, 90)), Map("FT2" -> ValueRange(0, 1))).fold(why => fail(why), identity)
    assert(c1.model.exists(m => pid.model.exists(_ eq m)) && c1.prepared.isEmpty)
    assert(c1.quality.zip(pid.quality).forall((q, q0) => math.abs(q - 2 * q0) < 1e-12), (c1.quality, pid.quality))
    val (_, cs) = Fixtures.runCycles(learnt.withController(c1), 50)
    assert(cs.forall(c => proposed(c, "P1") <= 90.0 + 1e-9))
    assert(pid.withRanges(Map.empty, Map("XX" -> ValueRange(0, 1))).left.exists(_.contains("no CV XX")))
  }

  it should "hold the applied MVs in Off, keep its model, and control again from them" in {
    val (s1, off) = Fixtures.runCycles(run(learnt, Command.SetMode(Mode.Off)), 30)
    val holding = off.forall(c => c.proposed == c.applied && c.status.exists(_.phase == "off"))
    assert(holding, off.lastOption.map(c => (c.status, c.proposed, c.applied)))
    assert(controller(s1).model.isDefined)
    val (_, back) = Fixtures.runCycles(run(s1, Command.SetMode(Mode.Control), Command.SetSetpoint("FT2", 0.6)), 150)
    val tracked = math.abs(cv(back.last, "FT2") - 0.6) < 0.01
    assert(tracked, cv(back.last, "FT2"))
  }

  it should "wait to start its step tests while excitation is not allowed" in {
    val s0 = run(bound(), Command.SetExcitation(false), parameter("learn_method", ParameterValue.Choice(LearnMethod.Steps.label)),
                 Command.SetMode(Mode.Learn))
    val (s1, waiting) = Fixtures.runCycles(s0, 20)
    val held = waiting.forall(c => c.proposed == c.applied && c.status.exists(_.message.contains("excitation is not allowed")))
    assert(held, waiting.lastOption.map(_.status))
    val (_, going) = Fixtures.runCycles(run(s1, Command.SetExcitation(true)), 150)
    assert(going.exists(_.status.exists(_.message.contains("step test"))), going.flatMap(_.status).map(_.message).distinct.take(5))
  }

  it should "make a within CV's override two loops, one per limit, choosing opposite candidates" in {
    val banded = config.copy(cvs = config.cvs.map(c => if c.name == "dP" then c.copy(kind = CvKind.Within) else c),
                             setpoints = config.setpoints - "dP" ++ Map(CvDescriptor.lowerOf("dP") -> 0.2, CvDescriptor.upperOf("dP") -> 1.8))
    assert(banded.problems.isEmpty, banded.problems)
    assert(banded.keys.contains("dP.lower") && banded.keys.contains("dP.upper") && !banded.keys.contains("dP"), banded.keys)
    val manual = ParameterValues(Map("tuning_rule" -> ParameterValue.Choice(Rule.Manual.label),
      "kp_FT2" -> ParameterValue.Real(100.0), "kp_FT1" -> ParameterValue.Real(7.0), "kp_dP" -> ParameterValue.Real(12.0)))
    val mvDs = banded.mvs.flatMap(n => Fixtures.kind.mvs.find(_.name == n))
    val laws = Laws.build(banded, mvDs, None, PidKind(banded).settings(manual)).fold(why => fail(why), identity)
    val overrides = laws.filter(_.kind == LawKind.Override)
    assert(overrides.map(_.key) == Vector("dP.lower", "dP.upper"), overrides.map(_.key))
    // kp > 0: more pump raises dP, so the upper limit keeps the lower candidate and the lower limit the higher.
    assert(overrides.map(_.lower) == Vector(false, true), overrides.map(l => (l.key, l.lower)))
  }

  it should "retune without a jump: rule and closed-loop time changed between two cycles" in {
    val (s, before) = Fixtures.runCycles(learnt, 1)
    val retuned = run(s, parameter("tuning_rule", ParameterValue.Choice(Rule.Imc.label)), parameter("tau_c_FT2", ParameterValue.Real(5.0)))
    val (_, after) = Fixtures.runCycles(retuned, 1)
    val jumps  = config.mvs.map(n => math.abs(proposed(after.head, n) - proposed(before.head, n)))
    val smooth = jumps.forall(_ < 0.05) && after.head.status.exists(_.phase == PidController.Controlling)
    assert(smooth, (jumps, after.head.status))
  }

  it should "refuse a manual loop with no gain, once, and control on hand-set gains without a model" in {
    // At the learning point, settled in Manual: without a model the pump's valve-position loop is idle, and FCV2 alone
    // has room for a small FT2 move only.
    val atPoint = Fixtures.runCycles(run(bound(), Command.SetStation(Station.Manual), Command.SetManualMv("P1", 68.2),
                                         Command.SetManualMv("FCV1", 66.7), Command.SetManualMv("FCV2", 85.0)), 120)._1
    val noGain = run(atPoint, Command.SetMode(Mode.Control), parameter("tuning_rule", ParameterValue.Choice(Rule.Manual.label)),
                     Command.SetStation(Station.Auto), Command.SetSetpoint("FT2", 0.466), Command.SetSetpoint("FT1", 3.99))
    val (_, refused) = Fixtures.runCycles(noGain, 5)
    assert(events(refused, "tuning-refused").size == 1 && refused.forall(_.status.exists(_.phase == PidController.Holding)))
    val gains = Vector("kp_FT2" -> 100.0, "ti_FT2" -> 0.2, "kp_FT1" -> 7.0, "ti_FT1" -> 0.2, "kp_dP" -> 12.0, "ti_dP" -> 0.2)
    val handSet = gains.foldLeft(noGain)((s, g) => run(s, parameter(g._1, ParameterValue.Real(g._2))))
    val (settled, _) = Fixtures.runCycles(handSet, 100)
    val (_, stepped) = Fixtures.runCycles(run(settled, Command.SetSetpoint("FT2", 0.476)), 200)
    val controlled = stepped.forall(_.status.exists(_.phase == PidController.Controlling)) && math.abs(cv(stepped.last, "FT2") - 0.476) < 0.003
    assert(controlled, (stepped.last.status, cv(stepped.last, "FT2")))
  }

  it should "track and hold the setpoints through nominal-day's opening hour, with measurement noise" in {
    val s0 = run(bound(Settings(measurementNoise = 0.005, seed = 3)), Command.SetMode(Mode.Learn))
    val (s1, _) = Fixtures.runCycles(s0, 700)
    val (s2, _) = Fixtures.runCycles(run(s1, Command.SetMode(Mode.Control)), 200)
    val (_, cs) = Fixtures.runCycles(run(s2, Command.SetSetpoint("FT2", 0.6)), 400)
    val tail  = cs.takeRight(100)
    val error = tail.map(c => math.abs(cv(c, "FT2") - 0.6)).sum / tail.size
    // The measurement noise is 0.005 of range, 0.01 m3/h on FT2: the true FT2 stays within about that of its setpoint
    // (0.011 measured at seed 3).
    val held  = error < 0.015 && tail.forall(c => cv(c, "dP") < 1.8)
    assert(held, error)
  }

  /** Learn by `method` for `cycles` cycles, with the parameters given. */
  private def learnBy(method: LearnMethod, cycles: Int, extra: (String, ParameterValue)*): (Simulation, Vector[Cycle]) =
    val chosen = (parameter("learn_method", ParameterValue.Choice(method.label)) +: extra.map((n, v) => parameter(n, v))).foldLeft(bound())(Fixtures.command)
    Fixtures.runCycles(run(chosen, Command.SetMode(Mode.Learn)), cycles)

  /** Learn by `method` for `cycles` cycles, with the parameters given, on a membrane that does not foul: on FT2 by FCV2
   *  the relay's swing barely clears its band and a drift leaves it on one side, and the closed-loop experiment's
   *  setpoint bump falls out of FCV2's reach. */
  private def learnFrozen(method: LearnMethod, cycles: Int, extra: (String, ParameterValue)*): (Simulation, Vector[Cycle]) =
    val chosen = run(bound(), (parameter("learn_method", ParameterValue.Choice(method.label)) +: extra.map((n, v) => parameter(n, v)) :+
                     Command.SetParameter(ParameterTarget.Plant, "accel", ParameterValue.Real(0.0)))*)
    Fixtures.runCycles(run(chosen, Command.SetMode(Mode.Learn)), cycles)

  /** Whether Learn identified once, refused nothing and kept dP within its learning limit. */
  private def learntWithin(cs: Vector[Cycle]): Boolean =
    events(cs, "model-identified").size == 1 && events(cs, "identification-refused").isEmpty &&
      cs.forall(c => cv(c, "dP") <= config.learnLimits("dP") + 0.02)

  private def phase(c: Cycle): String = c.status.fold("")(_.phase)

  "Learn by the PRBS" should "excite an MV without a learning point around where it started, never ramp it" in {
    val free     = "FCV1"
    val (_, cs)  = Fixtures.runCycles(run(bound(pid = PidKind(config.copy(learnPoint = config.learnPoint - free))), Command.SetMode(Mode.Learn)), 300)
    val exciting = cs.filter(phase(_) == "exciting")
    val start    = exciting.headOption.fold(Double.NaN)(mv(_, free))
    // The amplitude is 10 % of a range of 100, the start within 0.5 of the point.
    val around   = exciting.size > 200 && exciting.forall(c => math.abs(proposed(c, free) - start) <= 10.5)
    assert(around, (exciting.size, start, exciting.map(c => math.abs(proposed(c, free) - start)).maxOption))
  }

  it should "start its experiment when the station goes to Auto, after recording the operator's moves" in {
    val (manual, recording) = Fixtures.runCycles(run(bound(), Command.SetStation(Station.Manual), Command.SetMode(Mode.Learn)), 5)
    assert(recording.forall(phase(_) == "recording"), recording.map(_.status))
    val (_, auto) = Fixtures.runCycles(run(manual, Command.SetStation(Station.Auto)), 700)
    assert(phase(auto.head) == "approaching" && auto.exists(phase(_) == "exciting"), auto.map(phase).distinct)
    assert(events(auto, "model-identified").size == 1, auto.flatMap(_.events))
  }

  it should "record the operator's moves from the switch to Manual, after the cycles it has excited" in {
    def toManual(after: Int) =
      val (auto, before) = Fixtures.runCycles(run(bound(), Command.SetMode(Mode.Learn)), after)
      val (_, manual)    = Fixtures.runCycles(run(auto, Command.SetStation(Station.Manual)), 10)
      (before.count(phase(_) == "exciting"), manual)
    val (none, approaching) = toManual(2)
    assert(none == 0 && approaching.forall(phase(_) == "recording"), approaching.map(_.status))
    assert(approaching.last.status.exists(_.message.contains(": 10 of ")), approaching.last.status)
    val (excited, exciting) = toManual(100)
    assert(excited > 50 && exciting.forall(phase(_) == "recording"), (excited, exciting.map(_.status)))
    // The cycle that arrives at the learning point is shown as exciting, but not recorded.
    assert(exciting.last.status.exists(_.message.contains(s": ${excited - 1 + 10} of ")), (excited, exciting.last.status))
  }

  "The PID's Learn methods" should "identify a model by step tests, one MV at a time, and track the Quickstart's FT2 step on it" in {
    val (s, cs) = learnBy(LearnMethod.Steps, 400)
    assert(learntWithin(cs), cs.flatMap(_.events))
    val stepping = cs.exists(_.status.exists(_.message.startsWith("step test")))
    assert(stepping)
    val m = controller(s).model.getOrElse(fail("no model"))
    assert(m.arx.isDefined && m.pairs.size == config.pairs.size)
    val (controlled, _) = Fixtures.runCycles(run(s, Command.SetMode(Mode.Control)), 200)
    val (_, after) = Fixtures.runCycles(run(controlled, Command.SetSetpoint("FT2", 0.6)), 150)
    val tail    = after.takeRight(20)
    val tracked = tail.forall(c => math.abs(cv(c, "FT2") - 0.6) < 0.005 && math.abs(cv(c, "FT1") - 4.0) < 0.02)
    assert(tracked, tail.map(c => (cv(c, "FT2"), cv(c, "FT1"))))
  }

  /** After 30 cycles at the learning point, Control at the setpoints the point then holds (the membrane fouls during a
   *  long Learn: FT2 lower), then FT2 stepped down by 0.01 (FCV2 at 85 % has little room up): whether it is tracked on
   *  the ultimate points under `rule`, PI part only, and the cycles. FCV2 alone moves FT2 - without steady gains the
   *  pump's valve-position loop is idle; with derivative action the loops limit-cycle at the valves' rate
   *  (measured). */
  private def tracksOnUltimates(learnt: Simulation, rule: Rule): (Boolean, Vector[Cycle]) =
    val (s, rest)  = Fixtures.runCycles(learnt, 30)
    val (ft2, ft1) = (cv(rest.last, "FT2"), cv(rest.last, "FT1"))
    val ready = run(s, Command.SetMode(Mode.Control), parameter("tuning_rule", ParameterValue.Choice(rule.label)),
                    parameter("derivative", ParameterValue.Choice("off")), Command.SetSetpoint("FT2", ft2), Command.SetSetpoint("FT1", ft1))
    val (settled, _) = Fixtures.runCycles(ready, 100)
    val (_, stepped) = Fixtures.runCycles(run(settled, Command.SetSetpoint("FT2", ft2 - 0.01)), 200)
    (stepped.forall(_.status.exists(_.phase == PidController.Controlling)) && math.abs(cv(stepped.last, "FT2") - ft2 + 0.01) < 0.003, stepped)

  it should "read an ultimate point per loop by relay, refuse an FOPDT rule on it, and control by Tyreus-Luyben" in {
    val (s, cs) = learnFrozen(LearnMethod.Relay, 600)
    assert(learntWithin(cs), (cs.flatMap(_.events), cs.flatMap(_.status).map(_.message).distinct.takeRight(6)))
    val m = controller(s).model.getOrElse(fail("no model"))
    val points = m.arx.isEmpty && m.ultimates.map(p => (p.cv, p.mv)) == config.pairs && m.ultimates.forall(p => p.ku > 0 && p.pu > 0)
    assert(points, m)
    val (_, simc) = Fixtures.runCycles(run(s, Command.SetMode(Mode.Control)), 3)
    assert(events(simc, "tuning-refused").exists(_.message.contains("no FOPDT")), simc.flatMap(_.events))
    val (tracked, stepped) = tracksOnUltimates(s, Rule.TyreusLuyben)
    assert(tracked, (stepped.last.status, cv(stepped.last, "FT2")))
  }

  // Ziegler-Nichols' ultimate rule is not tested on uf-test: on a process answering within a sample its PI part, Ti =
  // Pu / 2, puts a closed-loop pole at -1.04 when the experiment stops one raise past Ku (by hand) - a limit cycle.
  it should "read an ultimate point per loop by the closed-loop experiment, and control on it by Tyreus-Luyben" in {
    // dP by P1 takes more than the default 600 cycles: its gain raised to 234 without a sustained oscillation (measured).
    val (s, cs) = learnFrozen(LearnMethod.Ziegler, 4600, "learn_cycles" -> ParameterValue.Integer(1500))
    assert(learntWithin(cs), (cs.flatMap(_.events), cs.flatMap(_.status).map(_.message).distinct.takeRight(6)))
    val m = controller(s).model.getOrElse(fail("no model"))
    assert(m.arx.isEmpty && m.ultimates.size == config.pairs.size, m)
    val (tracked, stepped) = tracksOnUltimates(s, Rule.TyreusLuyben)
    assert(tracked, (stepped.last.status, cv(stepped.last, "FT2")))
  }

  it should "refuse to step, relay or raise the gain in Manual: those methods move the MVs themselves" in {
    val (_, cs) = Fixtures.runCycles(run(bound(), parameter("learn_method", ParameterValue.Choice(LearnMethod.Relay.label)),
                                         Command.SetStation(Station.Manual), Command.SetMode(Mode.Learn)), 5)
    val held = cs.forall(_.status.exists(s => s.phase == PidController.Holding && s.message.contains("needs Auto")))
    assert(held, cs.last.status)
  }

  "The PID's parameters" should "refuse a Learn or a re-learning too long to identify, before a cycle is run (F_0018)" in {
    val most  = identify.Identification.maxRecords(config.cvs.size, config.mvs.size)
    val ctl   = controller(bound())
    def check(vs: (String, ParameterValue)*) = ctl.check(ParameterValues(vs.toMap))
    def largest(r: Either[Vector[ParameterFailure], Unit], name: String) = r.left.toOption.flatMap(_.collectFirst {
      case ParameterFailure.OutOfRange(`name`, _, _, hi) => hi
    })
    assert(check("learn_cycles" -> ParameterValue.Integer(most - 1)).isRight)
    assert(largest(check("learn_cycles" -> ParameterValue.Integer(most)), "learn_cycles").contains((most - 1).toDouble))
    // A relay's or a closed-loop experiment's bound records nothing identified.
    assert(check("learn_cycles" -> ParameterValue.Integer(100000), "learn_method" -> ParameterValue.Choice(LearnMethod.Relay.label)).isRight)
    val stages = Experiments.stages(config.mvs.size).size
    assert(largest(check("step_hold" -> ParameterValue.Integer(100000)), "step_hold").contains((most / stages - 1).toDouble))
    assert(largest(check("hybrid_cycles" -> ParameterValue.Integer(100000)), "hybrid_cycles").contains((most - 1).toDouble))
    // A run refuses the command, and the kind a binding with such a set.
    val refused = bound().command(parameter("learn_cycles", ParameterValue.Integer(100000)), EventSource.User)
    assert(refused.isLeft, refused.map(_._2))
    val bind = kind.bind(Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues(Map("hybrid_cycles" -> ParameterValue.Integer(100000))))
    assert(bind.isLeft, bind)
  }

  private def structured(s: Simulation, structure: Structure): Simulation =
    run(s, parameter("structure", ParameterValue.Choice(structure.label)))

  "The PID's structures" should "each track the Quickstart's FT2 step on the learnt model" in {
    val results = Vector(Structure.Decoupled, Structure.MimoPi).map { st =>
      val (settled, _) = Fixtures.runCycles(structured(learnt, st), 100)
      val (_, after)   = Fixtures.runCycles(run(settled, Command.SetSetpoint("FT2", 0.6)), 400)
      val tail = after.takeRight(20)
      (st, tail.forall(c => math.abs(cv(c, "FT2") - 0.6) < 0.005 && math.abs(cv(c, "FT1") - 4.0) < 0.02 &&
                            c.status.exists(_.phase == PidController.Controlling)), (cv(tail.last, "FT2"), cv(tail.last, "FT1"), tail.last.status))
    }
    assert(results.forall(_._2), results)
    // Time-shared serves one loop at a time: a loop off its turn drifts with the others' moves - the pump's
    // valve-position loop moves FT2 most - so it is held to its mean error.
    val (settled, _) = Fixtures.runCycles(structured(learnt, Structure.TimeShared), 100)
    val (_, after)   = Fixtures.runCycles(run(settled, Command.SetSetpoint("FT2", 0.6)), 800)
    val tail  = after.takeRight(200)
    val error = (tail.map(c => math.abs(cv(c, "FT2") - 0.6)).sum / tail.size, tail.map(c => math.abs(cv(c, "FT1") - 4.0)).sum / tail.size)
    assert(error._1 < 0.01 && error._2 < 0.04, error)
  }

  it should "switch structure without a bump: decentralised to each other between two cycles" in {
    val (s, before) = Fixtures.runCycles(learnt, 1)
    val jumps = Vector(Structure.Decoupled, Structure.MimoPi, Structure.TimeShared).map { st =>
      val (_, after) = Fixtures.runCycles(structured(s, st), 1)
      st -> config.mvs.map(n => math.abs(proposed(after.head, n) - proposed(before.head, n))).max
    }
    assert(jumps.forall(_._2 < 0.5), jumps)
  }

  it should "serve one loop at a time when time-shared, the others' MVs held, while dP's override acts every cycle" in {
    val (_, cs) = Fixtures.runCycles(run(structured(learnt, Structure.TimeShared), Command.SetSetpoint("FT2", 0.6)), 300)
    def turnOf(c: Cycle) = c.status.flatMap(_.message.split("; ").find(_.startsWith("turn: "))).map(_.drop(6))
    val turns = cs.flatMap(turnOf).distinct
    assert(turns.contains("FT2") && turns.contains("FT1"), turns)
    // While FT2 is served, FCV1 stays where it was (pairs of consecutive cycles in FT2's turn).
    val held = cs.sliding(2).collect { case Vector(a, b) if turnOf(a).contains("FT2") && turnOf(b).contains("FT2") =>
      math.abs(proposed(b, "FCV1") - proposed(a, "FCV1")) }.toVector
    assert(held.nonEmpty && held.forall(_ < 1e-9), held.take(5))
    val (_, limited) = Fixtures.runCycles(run(structured(learnt, Structure.TimeShared), Command.SetSetpoint("dP", 0.45)), 200)
    val kept = events(limited, "override-active").nonEmpty && limited.takeRight(20).forall(c => cv(c, "dP") < 0.46)
    assert(kept, limited.takeRight(5).map(c => (cv(c, "dP"), turnOf(c))))
  }

  it should "keep a loop whose MV is the operator's out of the multivariable PI: its error drives no other MV" in {
    val (settled, _) = Fixtures.runCycles(structured(learnt, Structure.MimoPi), 100)
    val (_, cs) = Fixtures.runCycles(run(settled, Command.SetMvStation("FCV2", Station.Manual), Command.SetManualMv("FCV2", 80),
                                         Command.SetSetpoint("FT2", 0.6)), 300)
    val tail = cs.takeRight(20)
    val ft1  = tail.forall(c => math.abs(cv(c, "FT1") - 4.0) < 0.02)
    assert(ft1, tail.takeRight(3).map(c => (cv(c, "FT1"), mv(c, "FCV1"), mv(c, "P1"))))
  }

  it should "hold, never propose NaN, when the multivariable PI's output is not finite" in {
    val (settled, cs) = Fixtures.runCycles(structured(learnt, Structure.MimoPi), 5)
    val last = cs.lastOption.getOrElse(fail("no cycle"))
    val in   = StepInput(last.cycle + 1, last.transmitted, Values(last.sp.byName + ("FT2" -> Double.NaN)), last.applied,
                         Station.Auto, Mode.Control, settled.controllerParameters)
    val (next, out) = controller(settled).step(in)
    val finite = config.mvs.forall(n => out.mv.get(n).forall(_.isFinite))
    assert(finite, out.mv)
    assert(out.events.exists(_.is(EventKind.LoopFailed)) && out.status.phase == PidController.Holding, (out.status, out.events))
    val restorable = kind.restore(next.snapshot, Fixtures.kind.mvs, Fixtures.kind.pvs, settled.controllerParameters).isRight
    assert(restorable, "the state kept is one a restore accepts")
  }

  "A PID snapshot" should "be refused with a time-shared turn older than any turn lasts" in {
    val snap = controller(learnt).snapshot
    def restored(cycles: Double) =
      val v = ujson.read(ujson.write(snap))
      v("turn") = ujson.Obj("loop" -> "FT2", "cycles" -> cycles)
      kind.restore(v, Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty)
    assert(restored(5).isRight)
    assert(restored(4294967296.0).isLeft && restored(PidController.MaxShift.toDouble).isLeft)
  }

  "The step tests" should "step an MV without a learning point around where it started, never ramp it" in {
    val mvDs = config.mvs.flatMap(n => Fixtures.kind.mvs.find(_.name == n))
    val free = config.mvs.head
    val cfg  = config.copy(learnPoint = config.learnPoint - free)
    val s    = kind.experimentSettings(ParameterValues.empty)
    val y    = Vector(0.5, 4.0, 0.5)
    val pv   = Vector(0.5, 4.0, 0.6, 0.1)
    val u0   = mvDs.map(d => cfg.learnPoint.getOrElse(d.name, d.initial))
    // As the controller does: the learning point recomputed each cycle, the applied MV standing in for a missing one.
    val (_, _, firstStage) = (1 to 12).foldLeft((Experiments.start(LearnMethod.Steps, u0), u0, Vector.empty[Double])) {
      case ((e, u, seen), _) =>
        val point = mvDs.zip(u).map((d, now) => cfg.learnPoint.getOrElse(d.name, now))
        Experiments.step(e, cfg, mvDs, point, y, u, pv, s) match
          case ExperimentOutcome.Going(next, proposal, _) =>
            (next, proposal, if e.stage == 0 && next.stage == 0 then seen :+ proposal.head else seen)
          case other => fail(other.toString)
    }
    val held = firstStage.size >= 3 && firstStage.distinct.size == 1
    assert(held, firstStage)
  }

  "A Control cycle" should "keep its laws and coupling while the parameters and the model are the same, and rebuild them on a change" in {
    val (s1, _) = Fixtures.runCycles(structured(learnt, Structure.MimoPi), 1)
    val (s2, _) = Fixtures.runCycles(s1, 1)
    val first   = controller(s1).prepared
    val kept    = first.exists(p => controller(s2).prepared.exists(_ eq p))
    assert(kept, "the same parameters and model: prepared once")
    val (s3, _) = Fixtures.runCycles(run(s2, parameter("mimo_epsilon", ParameterValue.Real(0.3))), 1)
    val rebuilt = first.exists(p => controller(s3).prepared.exists(q => !(q eq p)))
    assert(rebuilt, "a parameter changed: prepared again")
  }

  "The decoupled and multivariable structures" should "propose moves within the MVs' rate limits, as every loop does" in {
    val rates = config.mvs.flatMap(n => Fixtures.kind.mvs.find(_.name == n)).map(d => d.name -> d.rate)
    val faster = Vector(Structure.Decoupled, Structure.MimoPi).map { st =>
      val (_, cs) = Fixtures.runCycles(run(structured(learnt, st), Command.SetSetpoint("FT2", 0.7)), 30)
      st -> cs.flatMap { c =>
        rates.collect { case (n, Some(r)) if math.abs(c.proposed.get(n).getOrElse(0.0) - c.applied.get(n).getOrElse(0.0)) > r * 1.0 + 1e-9 =>
          (c.cycle, n, c.proposed.get(n).getOrElse(0.0) - c.applied.get(n).getOrElse(0.0)) }
      }
    }
    assert(faster.forall(_._2.isEmpty), faster.map((st, f) => (st, f.take(3))))
  }

  it should "make the penttinen-koivo PI on a model whose delay is two cycles, as on one of one" in {
    val m        = controller(learnt).model.getOrElse(fail("no model"))
    val delayed  = m.copy(arx = m.arx.map(_.copy(nk = 2)))
    val settings = kind.settings(ParameterValues(Map("structure" -> ParameterValue.Choice(Structure.MimoPi.label),
                                                     "mimo_method" -> ParameterValue.Choice(MimoMethod.PenttinenKoivo.label))))
    val once  = Structures.prepare(settings, config, Some(m))
    val twice = Structures.prepare(settings, config, Some(delayed))
    assert(once.isRight, once)
    // The same experiment one cycle later: the first Markov parameter, read at the model's own delay,
    // is the same.
    assert(twice == once, twice)
  }

  it should "refuse the decoupled and multivariable structures without steady gains: no model, or an ultimate point alone" in {
    val noModel = run(bound(), Command.SetMode(Mode.Control), parameter("tuning_rule", ParameterValue.Choice(Rule.Manual.label)),
                      parameter("kp_FT2", ParameterValue.Real(100.0)), parameter("kp_FT1", ParameterValue.Real(7.0)),
                      parameter("kp_dP", ParameterValue.Real(12.0)))
    val refusals = Vector(Structure.Decoupled, Structure.MimoPi).map { st =>
      val (_, cs) = Fixtures.runCycles(structured(noModel, st), 3)
      events(cs, "tuning-refused").map(_.message)
    }
    val said = refusals.forall(r => r.size == 1 && r.head.contains("needs a model: Learn with prbs or steps"))
    assert(said, refusals)
  }

  /** Hybrid in Auto from a learnt run, its window short and its threshold least, to drive the re-learning path. */
  private def hybrid(s: Simulation): Simulation =
    run(s, Command.SetMode(Mode.Hybrid), parameter("hybrid_window", ParameterValue.Integer(60)),
        parameter("hybrid_threshold", ParameterValue.Real(1e-6)), parameter("hybrid_floor", ParameterValue.Real(0.0)),
        parameter("hybrid_ratio", ParameterValue.Real(1.0)), parameter("hybrid_cycles", ParameterValue.Integer(120)))

  /** A PID bound afresh with `c`'s model, its quality unknown: Hybrid's absolute threshold then applies - with the
   *  model's own validation error the threshold is never below it, and a loop at rest stays under it. */
  private def unknownQuality(c: PidController): Simulation =
    val snap = ujson.copy(c.snapshot)
    snap("quality") = ujson.Null
    val ctl = kind.restore(snap, Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty).fold(f => fail(f.toString), identity)
    val s0  = Simulation.start(Fixtures.kind, Fixtures.plant(), Some(ctl), Settings(), controllerSchema = kind.parameters,
                               controllerId = Some("pid")).fold(f => fail(f.toString), identity)
    run(s0, Command.EnterPhase("Process"), Command.SetStation(Station.Auto))

  /** A PID bound afresh with `c`'s model, its steady gain of FT2 from FCV2 scaled by `factor` and its quality least, in
   *  `structure`, after 300 cycles of Control that bring the fresh plant to its setpoints: the first window of Hybrid
   *  re-learns, and the plant's gains stray from the model's. */
  private def strayed(c: PidController, factor: Double, structure: Structure): Simulation =
    val (i, j) = (config.cvs.indexWhere(_.name == "FT2"), config.mvs.indexOf("FCV2"))
    val model  = c.model.map(m => m.copy(gain = m.gain.map(g => g.updated(i, g(i).updated(j, g(i)(j) * factor)))))
    val s0     = Simulation.start(Fixtures.kind, Fixtures.plant(), Some(c.copy(model = model, quality = Some(1e-9))), Settings(),
                                  controllerSchema = kind.parameters, controllerId = Some("pid")).fold(f => fail(f.toString), identity)
    Fixtures.runCycles(structured(run(s0, Command.EnterPhase("Process"), Command.SetStation(Station.Auto), Command.SetMode(Mode.Control)),
                                  structure), 300)._1

  "The PID's Hybrid" should "re-learn by the PRBS when the window's error passes the threshold, then keep or swap the model" in {
    val (_, cs) = Fixtures.runCycles(hybrid(unknownQuality(controller(learnt))), 260)
    val kinds = cs.flatMap(_.events).map(_.kind)
    assert(kinds.contains("relearning") && kinds.exists(k => k == "model-swapped" || k == "model-kept"), kinds.distinct)
    assert(cs.flatMap(_.status).map(_.phase).contains("relearning"))
    assert(cs.forall(c => cv(c, "dP") < config.learnLimits("dP") + 0.15))
    // Back to control with the verdict, the loops started again from the MVs applied (then, at this threshold, the
    // next window re-learns again).
    val verdict = cs.find(_.events.exists(e => e.kind == "model-swapped" || e.kind == "model-kept"))
    assert(verdict.exists(_.status.exists(_.phase == PidController.Controlling)), verdict.map(_.status))
  }

  it should "abandon a re-learning the operator interrupts with Manual, and return to Auto controlling" in {
    val s0      = hybrid(unknownQuality(controller(learnt)))
    val (_, cs) = Fixtures.runCycles(s0, 260)
    val start   = cs.indexWhere(_.events.exists(_.kind == "relearning"))
    assert(start >= 0, cs.flatMap(_.events).map(_.kind).distinct)
    val (inRelearning, _) = Fixtures.runCycles(s0, start + 5)
    val (manual, held)    = Fixtures.runCycles(run(inRelearning, Command.SetStation(Station.Manual)), 3)
    val abandoned = held.flatMap(_.events).exists(_.kind == "relearning-abandoned")
    assert(abandoned, held.flatMap(_.events).map(_.kind))
    val (_, back) = Fixtures.runCycles(run(manual, Command.SetStation(Station.Auto)), 1)
    val controlling = back.head.status.exists(_.phase == PidController.Controlling)
    assert(controlling, back.head.status)
  }

  it should "defer a re-learning while a CV is above its learning limit, never start one it would refuse" in {
    // The learning limit on dP below where the loop runs: every window would start a re-learning and have it refused.
    val low = PidKind(config.copy(learnLimits = config.learnLimits.map((n, v) => n -> (if n == "dP" then 0.05 else v))))
    val snap = ujson.copy(controller(learnt).snapshot)
    snap("quality") = ujson.Null   // the absolute threshold, as unknownQuality: a loop at rest would stay under its own
    val ctl = low.restore(snap, Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty).fold(f => fail(f.toString), identity)
    val s0  = Simulation.start(Fixtures.kind, Fixtures.plant(), Some(ctl), Settings(), controllerSchema = low.parameters,
                               controllerId = Some("pid")).fold(f => fail(f.toString), identity)
    val (_, cs) = Fixtures.runCycles(hybrid(run(s0, Command.EnterPhase("Process"), Command.SetStation(Station.Auto))), 200)
    val started  = cs.flatMap(_.events).exists(_.kind == "relearning")
    val deferred = cs.flatMap(_.status).exists(_.message.contains("re-learning deferred"))
    assert(!started && deferred, cs.flatMap(_.status).map(_.message).distinct.take(5))
  }

  it should "keep the model in force when a decoupled candidate's gains stray from it, and measure the kept model again" in {
    def verdict(structure: Structure): Cycle =
      val (_, cs) = Fixtures.runCycles(hybrid(strayed(controller(learnt), 3.0, structure)), 260)
      cs.find(_.events.exists(e => e.kind == "model-swapped" || e.kind == "model-kept"))
        .getOrElse(fail(s"no verdict: ${cs.flatMap(_.events).map(_.kind).distinct}"))
    val decoupled = verdict(Structure.Decoupled)
    val refused   = decoupled.events.exists(e => e.kind == "model-kept" && e.message.contains("strays from the identified model's"))
    assert(refused, decoupled.events)
    // The kept model's reference is its error on the re-learning's records now, not the least it was given.
    val measured = decoupled.status.flatMap(_.quality).exists(_ > 1e-9)
    assert(measured, decoupled.status)
    // Loops tuned pair by pair read no inverted gain: no trust region.
    val decentralised = verdict(Structure.Decentralised)
    assert(!decentralised.events.exists(_.message.contains("strays")), decentralised.events)
  }

  it should "re-learn by steps of hybrid_amplitude, not of learn_amplitude" in {
    val (steps, _) = learnBy(LearnMethod.Steps, 400)
    val (_, cs)    = Fixtures.runCycles(hybrid(unknownQuality(controller(steps))), 400)
    val first      = cs.indexWhere(_.status.exists(_.message.startsWith("re-learning by steps")))
    assert(first > 0, cs.flatMap(_.status).map(_.message).distinct.take(5))
    val base  = cs(first - 1).applied
    val moves = cs.drop(first).takeWhile(_.status.exists(_.message.startsWith("re-learning by steps"))).flatMap { c =>
      config.mvs.flatMap(n => Fixtures.kind.mvs.find(_.name == n)).map(d =>
        math.abs(c.commanded.get(d.name).getOrElse(0.0) - base.get(d.name).getOrElse(0.0)) / d.range.span)
    }
    val amplitude = kind.hybridSettings(ParameterValues.empty).amplitude / 100
    val largest   = moves.max
    assert(largest <= amplitude + 1e-9 && largest > amplitude / 2, s"largest step $largest of range, hybrid_amplitude $amplitude")
  }

  it should "re-learn by step tests after a Learn by steps, and control on the ultimate points alone without re-learning" in {
    val (steps, _) = learnBy(LearnMethod.Steps, 400)
    val (_, cs) = Fixtures.runCycles(hybrid(unknownQuality(controller(steps))), 400)
    val bySteps = cs.exists(_.status.exists(_.message.startsWith("re-learning by steps")))
    assert(bySteps && cs.flatMap(_.events).exists(e => e.kind == "model-swapped" || e.kind == "model-kept"),
           cs.flatMap(_.events).map(_.kind).distinct)
    val (relay, _) = learnFrozen(LearnMethod.Relay, 600)
    val (_, ultimate) = Fixtures.runCycles(run(hybrid(relay), parameter("tuning_rule", ParameterValue.Choice(Rule.TyreusLuyben.label)),
                                               parameter("derivative", ParameterValue.Choice("off"))), 100)
    val said = ultimate.forall(_.status.exists(s => s.phase == PidController.Controlling && s.message.contains("Hybrid needs a model")))
    assert(said && !ultimate.flatMap(_.events).exists(_.kind == "relearning"), ultimate.last.status)
  }

  "The PID's autotuning" should "search the closed-loop times on the identified model within its budget, never returning worse" in {
    val ctl      = controller(learnt)
    val settings = ctl.autotuneSettings(ParameterValues.empty).copy(evaluations = 8)
    val found    = ctl.autotune(ParameterValues.empty, testkit.Rig.tuningTest, 0.005, 0L, settings).fold(e => fail(e), identity)
    info(f"measured: J ${found.before}%.5f -> ${found.after}%.5f in ${found.evaluations} evaluations; ${found.values.byName}")
    assert(found.evaluations <= 8 && found.after <= found.before)
    assert(found.values.byName.keySet == config.pairs.map((cv, _) => s"tau_c_$cv").toSet)
    val mimo = ctl.autotune(ParameterValues(Map("structure" -> ParameterValue.Choice(Structure.MimoPi.label))), testkit.Rig.tuningTest,
                            0.005, 0L, settings).fold(e => fail(e), identity)
    assert(mimo.values.byName.keySet == Set("mimo_epsilon", "mimo_delta") && mimo.after <= mimo.before)
    val manual = ctl.autotune(ParameterValues(Map("tuning_rule" -> ParameterValue.Choice(Rule.Manual.label))), testkit.Rig.tuningTest,
                              0.005, 0L, settings)
    assert(manual.left.exists(_.contains("choose the simc or imc")), manual)
    val none = controller(bound()).autotune(ParameterValues.empty, testkit.Rig.tuningTest, 0.005, 0L, settings)
    assert(none.left.exists(_.contains("needs a model")), none)
  }

  "The PID's experiments" should "read the ultimate gain of 1/(s+1)^3, direct and reverse acting, within 10 % of 8, by the relay and by the closed loop" in {
    // A sampled relay switches up to a sample late: at 0.1 s the lag read Ku 6.4 (measured), at 0.02 s it is a degree.
    val ts  = 0.02
    val u   = VariableDescriptor("U", VariableKind.MV, "%", ValueRange(0, 100), 50, None)
    val y   = CvDescriptor("Y", "", ValueRange(-20, 20), CvKind.Setpoint, Map("Y" -> 1.0))
    val cfg = PidConfig(Vector("U"), Vector(y), Map("Y" -> 0.0), Vector(PidLoop("Y", "U")))
    val s   = ExperimentSettings(10, 0.001, 60000, 60, 1.15, 800, ts, 0.025)
    // Three unit lags in series, each updated exactly over twenty sub-steps of the sample.
    def lags(x: Vector[Double], v: Double): Vector[Double] =
      val a = math.exp(-ts / 20)
      (1 to 20).foldLeft(x) { (z, _) =>
        val x0 = a * z(0) + (1 - a) * v
        val x1 = a * z(1) + (1 - a) * x0
        Vector(x0, x1, a * z(2) + (1 - a) * x1)
      }
    def ultimate(method: LearnMethod, acting: Double): PairUltimate =
      @annotation.tailrec
      def go(e: Experiment, x: Vector[Double], now: Double, k: Int): PairUltimate =
        if k > 60000 then fail(s"${method.label}: no point in $k cycles")
        else Experiments.step(e, cfg, Vector(u), Vector(50.0), Vector(x(2)), Vector(now), Vector(x(2)), s) match
          case ExperimentOutcome.Going(next, p, _) => go(next, lags(x, acting * (p(0) - 50)), p(0), k + 1)
          case ExperimentOutcome.Found(points)     => points.headOption.getOrElse(fail("no point"))
          case other                               => fail(other.toString)
      go(Experiments.start(method, Vector(50.0)), Vector(0.0, 0.0, 0.0), 50.0, 0)
    for acting <- Vector(1.0, -1.0); method <- Vector(LearnMethod.Relay, LearnMethod.Ziegler) do
      val p = ultimate(method, acting)
      // The period too: 2 pi / sqrt 3 = 3.63 s.
      assert(math.abs(p.ku - 8) < 0.8 && math.abs(p.pu - 3.628) < 0.36 && p.sign == acting, (method, p))
  }

  "The PID's model" should "read an FOPDT off a step response: Leonardo's fits, and a response within a sample" in {
    val ts    = 0.5
    val truth = Fopdt(2.0, 5.0, 1.0)
    val r     = fopdtStep(truth, (0 to 200).toVector.map(_ * ts)).fold(f => fail(f.toString), identity)
    val f     = PidModel.fit(r, ts).fold(why => fail(why), identity)
    val close = math.abs(f.k - 2.0) < 0.02 && math.abs(f.tau - 5.0) < 0.1 && math.abs(f.theta - 1.0) < 0.1
    assert(close, f)
    val fast  = PidModel.fit(Vector(0.0) ++ Vector.fill(60)(2.0), 1.0).fold(why => fail(why), identity)
    val read  = math.abs(fast.k - 2.0) < 1e-9 && fast.tau > 0 && fast.tau <= 1.0 && fast.theta < 1.0
    assert(read, fast)
    assert(PidModel.fit(Vector.fill(60)(0.0), 1.0).isLeft)
  }

  it should "refuse a pairing with a negative relative gain" in {
    // FT2 from FCV2 1, from FCV1 2; FT1 from FCV2 3, from FCV1 4: the diagonal's relative gain is 4 / (4 - 6) = -2.
    val gain = Vector(Vector(0.0, 2.0, 1.0), Vector(0.0, 4.0, 3.0), Vector(0.0, 0.0, 0.0))
    assert(PidModel.pairing(gain, config).left.exists(_.contains("negative relative gain")))
  }

  it should "write and read an ultimate-point model whole, and refuse one short of a pair" in {
    val m = PidModel.ultimate(config.pairs.map((c, v) => PairUltimate(c, v, 100.0, 2.0, -1.0)))
    assert(PidModel.read(ujson.read(PidModel.write(m).render()), config) == Right(m))
    val short = PidModel.write(m.copy(ultimates = m.ultimates.drop(1)))
    assert(PidModel.read(short, config).left.exists(_.contains("no point for FT2")))
  }

  "A PID configuration" should "be refused at bind when it is inconsistent" in {
    val bad = config.copy(loops = config.loops :+ PidLoop("dP", "P1"), valvePositions = Vector(ValvePosition("P1", "P9", 50)))
    val refused = PidKind(bad).bind(Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty) match
      case Left(BindFailure.Unsupported(why)) => why.contains("not a setpoint CV") && why.contains("no MV P9") && why.contains("two loops")
      case _                                  => false
    assert(refused)
  }

  "A PID snapshot" should "restore into the same controller, and refuse anything less than whole" in {
    val c    = controller(Fixtures.runCycles(run(learnt, Command.SetSetpoint("dP", 0.45)), 30)._1)
    val snap = c.snapshot
    def restored(v: ujson.Value) = kind.restore(v, Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty)
    assert(restored(ujson.read(snap.render())).map(_.snapshot) == Right(snap))
    def changed(f: ujson.Value => Unit) = { val v = ujson.copy(snap); f(v); restored(v) }
    assert(changed(_("format") = 2).left.exists(_.isInstanceOf[RestoreFailure.UnknownFormat]))
    assert(changed(_("model")("pairs").arr.remove(2)).left.exists(_.toString.contains("no FOPDT for dP")))
    assert(changed(_("states")("FT2").arr.remove(0)).left.exists(_.toString.contains("states")))
    assert(changed(_("overriding") = ujson.Arr("nope")).left.exists(_.toString.contains("overriding")))
    assert(changed(_("model")("gain")(0).arr.remove(0)).left.exists(_.toString.contains("model.gain")))
  }

  it should "refuse a model whose parts disagree on the sign of a pair's gain" in {
    val snap     = controller(learnt).snapshot
    val (cv, mv) = config.pairs.head
    val (i, j)   = (config.cvs.indexWhere(_.name == cv), config.mvs.indexOf(mv))
    def flipped(gain: Boolean, k: Boolean) =
      val v = ujson.copy(snap)
      if gain then v("model")("gain")(i)(j) = -v("model")("gain")(i)(j).num
      if k then v("model")("pairs").arr.filter(p => p("cv").str == cv && p("mv").str == mv).foreach(p => p("k") = -p("k").num)
      kind.restore(v, Fixtures.kind.mvs, Fixtures.kind.pvs, ParameterValues.empty)
    assert(flipped(gain = false, k = false).isRight)
    // The last flips both: they agree with each other, and not with the ARX model.
    for (gain, k) <- Vector((true, false), (false, true), (true, true)) do
      assert(flipped(gain, k).left.exists(_.toString.contains(s"sign of $cv from $mv")), (gain, k))
  }

  "An exported PID run" should "import into one that goes on exactly as the original" in {
    val registry = Export.Registry(id => PlantModels.load(id).toOption, id => app.Controllers.kinds.get(id))
    val original = Fixtures.runCycles(run(learnt, Command.SetSetpoint("FT2", 0.6)), 20)._1
    val restored = Export.restore(ujson.read(Export.document(original, "test").render()), registry).fold(f => fail(f.mkString("; ")), identity)
    assert(Fixtures.runCycles(restored, 30)._2 == Fixtures.runCycles(original, 30)._2)
  }
