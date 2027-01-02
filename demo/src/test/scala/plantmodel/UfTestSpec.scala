package it.grypho.scala.aiace
package plantmodel

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

/** `uf-test` against hand checks, recomputed exactly (the regularised square roots
 *  and the channel drop included), with fouling frozen (`accel` 0) so each check is one operating point.
 */
class UfTestSpec extends AnyFlatSpec:

  private val kind   = PlantModels.load("uf-test").fold(f => fail(f.mkString("; ")), identity)
  private val frozen = ParameterValues(Map("accel" -> ParameterValue.Real(0.0)))

  private def model(config: ParameterValues = frozen, fouling: Double = 0.0): PlantModel =
    kind.instantiate(config).flatMap { m =>
      if fouling == 0.0 then Right(m)
      else
        val snap = m.snapshot
        snap("states")("F") = fouling
        kind.restore(snap, config).left.map(f => PlantModelFailure.Invalid(f.toString))
    }.fold(f => fail(f.toString), identity)

  /** Steps `seconds` cycles of 1 s with the MVs held; the last step's result. */
  private def settle(m: PlantModel, mv: Values, seconds: Int): PlantStep =
    val first = m.step(mv, 1.0).fold(f => fail(f.toString), identity)
    (2 to seconds).foldLeft(first)((s, _) => s.next.step(mv, 1.0).fold(f => fail(f.toString), identity))

  private def near(actual: Option[Double], expected: Double, relative: Double) =
    actual.exists(a => math.abs(a - expected) <= relative * math.abs(expected))

  "uf-test" should "load with its three MVs, four PVs, two phases and its diagram" in {
    assert(kind.id == "uf-test")
    assert(kind.mvs.map(m => (m.name, m.rate)) == Vector(("P1", Some(10.0)), ("FCV1", Some(5.0)), ("FCV2", Some(5.0))))
    assert(kind.pvs.map(_.name) == Vector("FT1", "FT2", "PT1", "PT2"))
    assert(kind.phases.map(p => (p.name, p.controllerActive)) == Vector(("Start", false), ("Process", true)))
    assert(kind.phases.headOption.map(_.presets).contains(Values.of("P1" -> 60.0, "FCV1" -> 100.0, "FCV2" -> 0.0)))
    assert(kind.diagram.contains("uf-test.svg"))
    assert(kind.pvs.forall(p => p.range.contains(p.initial)))
  }

  it should "follow a valve move at a long sample time as at 1 s, finite (F_0019)" in {
    val nominal = Values.of("P1" -> 68.199, "FCV1" -> 66.667, "FCV2" -> 100.0)
    val moved   = Values.of("P1" -> 68.199, "FCV1" -> 40.0, "FCV2" -> 100.0)
    // 240 s of plant time: 120 at the nominal point, then 120 with FCV1 closed to 40 %.
    def run(ts: Double): PlantStep =
      val n     = (120 / ts).toInt
      val steps = Vector.fill(n)(nominal) ++ Vector.fill(n)(moved)
      steps.tail.foldLeft(model().step(steps.head, ts).fold(f => fail(s"Ts $ts: $f"), identity)) { (s, mv) =>
        s.next.step(mv, ts).fold(f => fail(s"Ts $ts: $f"), identity)
      }
    val (fast, slow) = (run(1.0), run(5.0))
    val close = Vector("FT1", "FT2", "PT1", "PT2").forall(n => near(slow.pv.get(n), fast.pv.get(n).getOrElse(Double.NaN), 0.01))
    assert(close, (fast.pv, slow.pv))
  }

  "The Start phase" should "settle at PT1 = 0.304 bar, FT1 = 3.86 m3/h, no permeate and PT2 = PT1" in {
    val s = settle(model(), Values.of("P1" -> 60.0, "FCV1" -> 100.0, "FCV2" -> 0.0), 120)
    assert(near(s.pv.get("PT1"), 0.3042, 0.01), s.pv)
    assert(near(s.pv.get("FT1"), 3.861, 0.01), s.pv)
    assert(s.pv.get("FT2").exists(math.abs(_) < 1e-9), s.pv)
    assert((for a <- s.pv.get("PT1"); b <- s.pv.get("PT2") yield math.abs(a - b)).exists(_ < 1e-3), s.pv)
    assert(!s.alarms.values.exists(identity))
  }

  "The nominal Process point, clean" should "give FT2 0.5, FT1 4.0, PT1 0.5625, PT2 0.0625" in {
    val s = settle(model(), Values.of("P1" -> 68.199, "FCV1" -> 66.667, "FCV2" -> 100.0), 120)
    assert(near(s.pv.get("FT2"), 0.5, 0.02), s.pv)
    assert(near(s.pv.get("FT1"), 4.0, 0.02), s.pv)
    assert(near(s.pv.get("PT1"), 0.5625, 0.02), s.pv)
    assert(near(s.pv.get("PT2"), 0.0625, 0.03), s.pv)
  }

  "The fouled point, F = 2.6" should "need PT1 - PT2 = 1.8 bar, the controller's limit, for the same flows" in {
    val s = settle(model(fouling = 2.6), Values.of("P1" -> 94.79, "FCV1" -> 36.64, "FCV2" -> 100.0), 120)
    assert(near(s.pv.get("FT2"), 0.5, 0.02), s.pv)
    assert(near(for a <- s.pv.get("PT1"); b <- s.pv.get("PT2") yield a - b, 1.8, 0.02), s.pv)
    assert(!s.alarms.values.exists(identity))
  }

  "The membrane" should "break above dP_break, stay broken, and pass five times the flux" in {
    val fouled = model(fouling = 2.6)
    val broken = settle(fouled, Values.of("P1" -> 100.0, "FCV1" -> 0.0, "FCV2" -> 100.0), 60)
    assert(broken.alarms.get("membrane_break").contains(true))
    val back   = Values.of("P1" -> 94.79, "FCV1" -> 36.64, "FCV2" -> 100.0)
    val after  = settle(broken.next, back, 120)
    val intact = settle(fouled, back, 120)
    assert(after.alarms.get("membrane_break").contains(true), "latched")
    assert(intact.alarms.get("membrane_break").contains(false))
    // The damaged membrane passes more permeate at a lower transmembrane pressure.
    assert((for a <- after.pv.get("FT2"); i <- intact.pv.get("FT2") yield a > i * 1.05).contains(true), (after.pv, intact.pv))
  }

  "The integration" should "stay finite from the initial state and through a valve opening from closed" in {
    val start = settle(model(ParameterValues.empty), Values.of("P1" -> 100.0, "FCV1" -> 100.0, "FCV2" -> 0.0), 5)
    val open  = settle(start.next, Values.of("P1" -> 10.0, "FCV1" -> 100.0, "FCV2" -> 100.0), 120)
    assert(open.pv.byName.values.forall(_.isFinite), open.pv)
    assert(open.pv.get("PT1").exists(_ >= 0.0), open.pv)
  }

  it should "stay finite and near zero pressure with the pump stopped and both valves open" in {
    // The one operating point that holds the pressures where the regularised valve law is stiffest.
    val running = settle(model(), Values.of("P1" -> 68.199, "FCV1" -> 66.667, "FCV2" -> 100.0), 30)
    val stopped = settle(running.next, Values.of("P1" -> 0.0, "FCV1" -> 100.0, "FCV2" -> 100.0), 120)
    assert(stopped.pv.byName.values.forall(_.isFinite), stopped.pv)
    assert(stopped.pv.get("PT1").exists(p => math.abs(p) < 0.01), stopped.pv)
    assert(stopped.pv.get("FT2").exists(q => math.abs(q) < 0.05), stopped.pv)
  }

  "The algebraic hydraulics" should "dead-head the pump at its shut-off head with both valves shut, and hold no pressure once it stops" in {
    val shut = settle(model(), Values.of("P1" -> 80.0, "FCV1" -> 0.0, "FCV2" -> 0.0), 60)
    assert(near(shut.pv.get("PT1"), 3.0 * 0.8 * 0.8, 1e-4) && shut.pv.get("FT1").exists(q => math.abs(q) < 1e-3), shut.pv)
    assert((for a <- shut.pv.get("PT1"); b <- shut.pv.get("PT2") yield math.abs(a - b)).exists(_ < 1e-6), shut.pv)
    assert(!shut.alarms.values.exists(identity))
    val idle = settle(shut.next, Values.of("P1" -> 0.0, "FCV1" -> 0.0, "FCV2" -> 0.0), 60)
    assert(idle.pv.byName.values.forall(v => math.abs(v) < 1e-3), idle.pv)
  }

  it should "leave the transmitters' damping as the only lag behind a valve's move, and the pump's speed behind its command" in {
    val nominal = Values.of("P1" -> 68.199, "FCV1" -> 66.667, "FCV2" -> 100.0)
    val start   = settle(model(), nominal, 60)
    def fraction(moved: Values, pv: String) =
      val before = start.pv.get(pv).getOrElse(Double.NaN)
      val one    = settle(start.next, moved, 1)
      val steady = settle(one.next, moved, 60)
      (one.pv.get(pv).getOrElse(Double.NaN) - before) / (steady.pv.get(pv).getOrElse(Double.NaN) - before)
    // tau_pt 0.5 s: 1 - e^-2 of the change after a cycle, less the valve's own 0.05 s.
    val valve = fraction(nominal.updated("FCV1", 50.0), "PT1")
    assert(valve > 0.80 && valve < 0.88, valve)
    // tau_p 2 s behind tau_ft 1 s: a second-order start, far from the end after a cycle.
    val pump = fraction(nominal.updated("P1", 75.0), "FT1")
    assert(pump > 0.05 && pump < 0.25, pump)
  }

  "The pump" should "start again after standing still for any time, from a snapshot too" in {
    val rest  = Values.of("P1" -> 0.0, "FCV1" -> 66.667, "FCV2" -> 85.0)
    val moved = rest.updated("P1", 10.0)
    val from  = settle(model(), Values.of("P1" -> 68.199, "FCV1" -> 66.667, "FCV2" -> 85.0), 60).next
    // At rest the unknowns decay towards 0 without reaching it: a tiny warm start once left the solver no first step.
    val (_, _, refused) = Vector(1, 10, 50, 60, 75, 120, 200, 300, 400, 900).foldLeft((from, 0, Vector.empty[(Int, Any)])) {
      case ((m, rested, bad), seconds) =>
        val still    = settle(m, rest, seconds - rested).next
        val restored = kind.restore(still.snapshot, frozen).fold(f => fail(f.toString), identity)
        val started  = Vector(still, restored).map(_.step(moved, 1.0))
        (still, seconds, bad ++ started.flatMap(_.left.toOption).map(seconds -> _))
    }
    assert(refused.isEmpty, refused)
  }

  "A snapshot" should "restore the same plant model, a latched alarm and its effect included" in {
    val broken = settle(model(fouling = 2.6), Values.of("P1" -> 100.0, "FCV1" -> 0.0, "FCV2" -> 100.0), 60).next
    assert(kind.restore(broken.snapshot, frozen) == Right(broken))
  }

  it should "be refused when it lacks a state or has another format" in {
    val snap = model().snapshot
    snap("states").obj.remove("F")
    assert(kind.restore(snap, frozen).isLeft)
    val other = model().snapshot
    other("format") = 99
    assert(kind.restore(other, frozen).left.exists(_.isInstanceOf[RestoreFailure.UnknownFormat]))
  }

  "withParameters" should "change a parameter for the next steps, refuse an unknown one, and keep alarm effects" in {
    val mv      = Values.of("P1" -> 68.199, "FCV1" -> 66.667, "FCV2" -> 100.0)
    val faster  = model().withParameters(ParameterValues(Map("LpA" -> ParameterValue.Real(2.0)))).fold(f => fail(f.toString), identity)
    assert(settle(faster, mv, 120).pv.get("PT1") != settle(model(), mv, 120).pv.get("PT1"))
    assert(model().withParameters(ParameterValues(Map("nope" -> ParameterValue.Real(1.0)))) ==
      Left(PlantModelFailure.Parameters(Vector(ParameterFailure.Unknown("nope")))))
    val broken = settle(model(fouling = 2.6), Values.of("P1" -> 100.0, "FCV1" -> 0.0, "FCV2" -> 100.0), 60).next
    assert(broken.withParameters(ParameterValues(Map("damage" -> ParameterValue.Real(1.0)))) == Right(broken))
  }

  "A step" should "refuse a bad time step, a missing MV and a non-finite MV, naming them" in {
    val m  = model()
    val mv = Values.of("P1" -> 60.0, "FCV1" -> 100.0, "FCV2" -> 0.0)
    assert(m.step(mv, 0.0) == Left(StepFailure.InvalidTimeStep(0.0)))
    assert(m.step(Values.of("P1" -> 60.0, "FCV1" -> 100.0), 1.0) == Left(StepFailure.MissingInput("FCV2")))
    assert(m.step(mv.updated("FCV1", Double.NaN), 1.0) == Left(StepFailure.NotFinite("FCV1")))
  }

  "instantiate" should "refuse parameters outside the schema, every one of them" in {
    val bad = ParameterValues(Map("LpA" -> ParameterValue.Real(-1.0), "nope" -> ParameterValue.Real(1.0)))
    assert(kind.instantiate(bad).left.exists {
      case PlantModelFailure.Parameters(fs) => fs.size == 2
      case _                                => false
    })
  }
