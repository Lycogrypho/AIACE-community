package it.grypho.scala.aiace
package simulation

import contract.*
import plantmodel.StepFailure
import org.scalatest.flatspec.AnyFlatSpec

import Command.*
import Fixtures.*

class SimulationSpec extends AnyFlatSpec:

  private val Process = Command.EnterPhase("Process")
  private def mv(c: Cycle, n: String) = c.applied.get(n).getOrElse(Double.NaN)

  "A simulation" should "start in the first phase, in Manual, at the descriptors' initial MVs" in {
    val s = simulation()
    assert(s.phase.contains("Start"))
    assert(s.station == Station.Manual)
    assert(s.applied == Values.of("P1" -> 60.0, "FCV1" -> 100.0, "FCV2" -> 0.0))
  }

  it should "count cycles and plant time in steps of Ts" in {
    val (_, cs) = runCycles(simulation(Settings(ts = 0.5)), 4)
    assert(cs.map(c => (c.cycle, c.time)) == Vector((0L, 0.5), (1L, 1.0), (2L, 1.5), (3L, 2.0)))
  }

  it should "refuse a sample time or a rate outside the bounds a run's import keeps (F_0019)" in {
    def start(settings: Settings) = Simulation.start(kind, plant(), None, settings)
    assert(start(Settings(ts = Settings.TsRange.hi)).isRight)
    assert(start(Settings(ts = Settings.TsRange.lo)).isRight)
    val refused = Vector(Settings(ts = 2e6), Settings(ts = Settings.TsRange.lo / 2), Settings(rates = Map("FCV2" -> 2e9)))
      .map(s => s -> start(s).left.toOption)
    assert(refused.forall(_._2.isDefined), refused)
  }

  "The actuators" should "ramp towards the commanded MV at its rate limit, and hold there" in {
    val s = command(command(simulation(), Process), SetManualMv("FCV2", 100))
    val (_, cs) = runCycles(s, 25)
    assert(cs.take(20).map(mv(_, "FCV2")) == (1 to 20).map(_ * 5.0).toVector)
    assert(cs.drop(20).forall(mv(_, "FCV2") == 100.0))
  }

  it should "take a rate override from the settings (AIACE O35)" in {
    val s = command(command(simulation(Settings(rates = Map("FCV2" -> 50))), Process), SetManualMv("FCV2", 100))
    assert(runCycles(s, 2)._2.map(mv(_, "FCV2")) == Vector(50.0, 100.0))
  }

  "Without noise" should "transmit the true values unchanged, both ways" in {
    val (_, cs) = runCycles(simulation(), 30)
    assert(cs.forall(c => c.transmitted == c.pv && c.delivered == c.applied))
  }

  "Measurement noise" should "have sigma = level x range, and stay inside the range" in {
    val (_, cs) = runCycles(simulation(Settings(measurementNoise = 0.02, seed = 7)), 2060)
    val steady = cs.drop(60)
    val r      = steady.map(c => c.transmitted.get("PT1").getOrElse(0.0) - c.pv.get("PT1").getOrElse(0.0))
    val mean   = r.sum / r.size
    val sigma  = math.sqrt(r.map(x => (x - mean) * (x - mean)).sum / (r.size - 1))
    assert(math.abs(sigma - 0.02 * 4) < 0.1 * 0.02 * 4, sigma)
    assert(math.abs(mean) < 0.01, mean)
    // FT2 is zero in Start: noise is clipped at the range's low end, never negative.
    val ft2 = steady.map(_.transmitted.get("FT2").getOrElse(-1.0))
    assert(ft2.forall(_ >= 0.0) && ft2.contains(0.0) && ft2.exists(_ > 0.0))
  }

  it should "replay exactly from the same seed, and differ with another" in {
    def cycles(seed: Long) = runCycles(simulation(Settings(measurementNoise = 0.02, actuatorNoise = 0.01, seed = seed)), 50)._2
    assert(cycles(3) == cycles(3))
    assert(cycles(3).map(_.transmitted) != cycles(4).map(_.transmitted))
  }

  "Actuator noise" should "reach the plant model, not the actuator positions the controller is given" in {
    val ctl = FixedController(Values.of("P1" -> 68.0, "FCV1" -> 67.0, "FCV2" -> 80.0))
    val s   = command(command(simulation(Settings(actuatorNoise = 0.01, seed = 1), Some(ctl)), Process), SetStation(Station.Auto))
    val (end, cs) = runCycles(s, 40)
    assert(cs.exists(c => c.delivered != c.applied))
    assert(cs.drop(30).forall(c => c.applied == Values.of("P1" -> 68.0, "FCV1" -> 67.0, "FCV2" -> 80.0)))
    val seen = end.controller.collect { case f: FixedController => f.seen.map(_.applied) }.getOrElse(Vector.empty)
    assert(seen == cs.map(_.applied))
  }

  "In Auto" should "apply the controller's MVs, clipped to their ranges" in {
    val ctl = FixedController(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 180.0))
    val s   = command(command(simulation(controller = Some(ctl)), Process), SetStation(Station.Auto))
    val (_, cs) = runCycles(s, 40)
    assert(cs.lastOption.map(_.commanded).contains(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 100.0)))
    assert(cs.lastOption.map(_.applied).contains(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 100.0)))
  }

  "In Manual" should "apply the operator's MVs while the controller keeps stepping on them (AIACE Q12)" in {
    val ctl  = FixedController(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 80.0))
    val auto = runCycles(command(command(simulation(controller = Some(ctl)), Process), SetStation(Station.Auto)), 30)._1
    val man  = command(command(auto, SetStation(Station.Manual)), SetManualMv("FCV2", 50))
    // Switching to Manual starts the operator from the current positions: no jump on the operator's side.
    assert(man.manual == Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 50.0))
    val (end, cs) = runCycles(man, 10)
    assert(cs.lastOption.map(_.applied).contains(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 50.0)))
    val seen = end.controller.collect { case f: FixedController => f.seen }.getOrElse(Vector.empty)
    assert(seen.size == 40)
    assert(seen.takeRight(10).forall(_.station == Station.Manual))
    assert(seen.takeRight(10).map(_.applied) == cs.map(_.applied))
    assert(cs.forall(_.proposed == Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 80.0)))
  }

  "A command" should "be refused when it cannot apply, naming why" in {
    val plain = simulation()
    val ctl   = simulation(controller = Some(FixedController(Values.empty)))
    def refused(s: Simulation, c: Command) = s.command(c, EventSource.User).left.toOption
    assert(refused(command(plain, Process), SetStation(Station.Auto)).contains(CommandFailure.NoController))
    assert(refused(ctl, SetStation(Station.Auto)).contains(CommandFailure.PhaseHoldsManual("Start")))
    assert(refused(ctl, SetSetpoint("nope", 1)).contains(CommandFailure.UnknownVariable("nope")))
    assert(refused(ctl, SetSetpoint("FT2", 3)).contains(CommandFailure.OutOfRange("FT2", 3, ValueRange(0, 2))))
    assert(refused(plain, SetManualMv("FCV2", 120)).contains(CommandFailure.OutOfRange("FCV2", 120, ValueRange(0, 100))))
    assert(refused(plain, SetNoise(-0.1, 0)).contains(CommandFailure.InvalidNoise(-0.1)))
    assert(refused(plain, EnterPhase("Nope")).contains(CommandFailure.UnknownPhase("Nope")))
    assert(refused(plain, SetOffset("FCV2", 1)).contains(CommandFailure.UnknownVariable("FCV2")))
  }

  "A batch of setpoints" should "apply whole between two cycles, or be refused whole with every reason (AIACE F_0150)" in {
    val ctl = simulation(controller = Some(FixedController(Values.empty)))
    def refused(c: Command) = ctl.command(c, EventSource.User).left.toOption
    val applied = ctl.command(SetSetpoints(Map("FT2" -> 0.5)), EventSource.User).toOption
    assert(applied.exists((s, e) => s.sp.get("FT2").contains(0.5) && e.kind == "setpoint" && e.message == "FT2 = 0.5"), applied)
    assert(refused(SetSetpoints(Map("FT2" -> 0.5, "nope" -> 1))).contains(CommandFailure.UnknownVariable("nope")))
    val both = refused(SetSetpoints(Map("FT2" -> 3, "nope" -> 1)))
    assert(both.exists {
      case CommandFailure.Several(fs) => fs.toSet == Set(CommandFailure.OutOfRange("FT2", 3, ValueRange(0, 2)), CommandFailure.UnknownVariable("nope"))
      case _                          => false
    }, both)
    assert(refused(SetSetpoints(Map.empty)).contains(CommandFailure.Empty))
  }

  it should "be an event with its source" in {
    val e = simulation().command(Process, EventSource.Scenario).map(_._2)
    assert(e.exists(ev => ev.source == EventSource.Scenario && ev.kind == "phase"))
  }

  "Entering a phase that holds Manual" should "force Manual and preset the operator's MVs" in {
    val ctl  = FixedController(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 80.0))
    val auto = runCycles(command(command(simulation(controller = Some(ctl)), Process), SetStation(Station.Auto)), 5)._1
    val back = command(auto, EnterPhase("Start"))
    assert(back.station == Station.Manual)
    assert(back.manual == Values.of("P1" -> 60.0, "FCV1" -> 100.0, "FCV2" -> 0.0))
  }

  "A link offset" should "shift the transmitted PV only" in {
    val (_, cs) = runCycles(command(simulation(), SetOffset("PT1", 0.1)), 30)
    assert(cs.forall(c => (for t <- c.transmitted.get("PT1"); p <- c.pv.get("PT1") yield math.abs(t - p - 0.1) < 1e-12).contains(true)))
  }

  "An alarm" should "be an event when it is raised, once" in {
    val fouled = Fixtures.kind.restore({ val s = plant().snapshot; s("states")("F") = 2.6; s }, ParameterValues.empty)
      .fold(f => fail(f.toString), identity)
    val s = command(command(command(simulation(plantModel = fouled), Process), SetManualMv("FCV1", 0)), SetManualMv("FCV2", 100))
    val (_, cs) = runCycles(command(s, SetManualMv("P1", 100)), 80)
    val alarms = cs.flatMap(_.events).filter(_.kind == "alarm")
    assert(alarms.size == 1, alarms)
    assert(alarms.forall(_.source == EventSource.PlantModel))
    assert(cs.lastOption.exists(_.alarms.get("membrane_break").contains(true)))
  }

  "A parameter command" should "change the plant model's parameters, or the controller's, validated" in {
    val schema = ParameterSchema(Vector(ParameterSpec("w_FT1", "", ParameterKind.Real(0.01, 10), ParameterValue.Real(0.2), "")))
    val s = simulation(controller = Some(FixedController(Values.empty)), controllerSchema = schema)
    val plantSet = command(s, SetParameter(ParameterTarget.Plant, "LpA", ParameterValue.Real(2.0)))
    assert(plantSet.plantParameters.real("LpA").contains(2.0))
    val ctlSet = command(s, SetParameter(ParameterTarget.Controller, "w_FT1", ParameterValue.Real(0.5)))
    assert(ctlSet.controllerParameters.real("w_FT1").contains(0.5))
    def refused(c: Command) = s.command(c, EventSource.User).left.toOption
    assert(refused(SetParameter(ParameterTarget.Controller, "zz", ParameterValue.Real(1))) ==
      Some(CommandFailure.Parameters(Vector(ParameterFailure.Unknown("zz")))))
    assert(refused(SetParameter(ParameterTarget.Plant, "LpA", ParameterValue.Real(-1))) ==
      Some(CommandFailure.Parameters(Vector(ParameterFailure.OutOfRange("LpA", -1, 0.1, 10)))))
  }

  "A refused plant model step" should "stop the simulation with the plant model's reason" in {
    assert(simulation(plantModel = RefusingPlant).step.left.toOption.contains(SimulationFailure.Plant(StepFailure.NotFinite("x"))))
  }

  "An MV in manual" should "take the operator's value in Auto while the others take the controller's (AIACE F_0032)" in {
    val ctl  = FixedController(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 80.0))
    val auto = command(command(simulation(controller = Some(ctl)), Process), SetStation(Station.Auto))
    val (ramped, _) = runCycles(auto, 30)
    val held = command(ramped, SetMvStation("FCV2", Station.Manual))
    // Bumpless: the operator starts from the actuator's position, not from a value of their own.
    assert(held.manualMvs == Set("FCV2") && held.manual.get("FCV2") == ramped.applied.get("FCV2"))
    val (s1, cs) = runCycles(command(held, SetManualMv("FCV2", 40)), 20)
    assert(cs.last.commanded == Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 40.0))
    assert(math.abs(mv(cs.last, "FCV2") - 40) < 1e-9)
    val told = s1.controller.collect { case f: FixedController => f.seen.last }
    assert(told.exists(in => in.manual == Set("FCV2") && in.station == Station.Auto && in.held("FCV2") && !in.held("P1")))
    val (_, back) = runCycles(command(s1, SetMvStation("FCV2", Station.Auto)), 2)
    assert(back.last.commanded.get("FCV2").contains(80.0))
  }

  it should "be refused for an unknown MV, and kept through global Manual and back" in {
    val ctl = FixedController(Values.of("P1" -> 70.0, "FCV1" -> 60.0, "FCV2" -> 80.0))
    val s   = command(simulation(controller = Some(ctl)), Process)
    assert(s.command(SetMvStation("XV9", Station.Manual), EventSource.User).left.toOption.contains(CommandFailure.UnknownVariable("XV9")))
    val (held, event) = s.command(SetMvStation("FCV1", Station.Manual), EventSource.User).fold(f => fail(f.toString), identity)
    assert(event.kind == EventKind.Station.wire && event.message == "FCV1 Manual")
    val again = command(command(command(held, SetStation(Station.Auto)), SetStation(Station.Manual)), SetStation(Station.Auto))
    assert(again.manualMvs == Set("FCV1"))
    assert(command(again, SetMvStation("FCV1", Station.Auto)).manualMvs.isEmpty)
  }
