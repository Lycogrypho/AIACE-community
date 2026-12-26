package it.grypho.scala.aiace
package controller
package tune

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

class MonitorSpec extends AnyFlatSpec:

  private val ft2  = CvDescriptor("FT2", "m3/h", ValueRange(0, 2), CvKind.Setpoint, Map("FT2" -> 1.0))
  private val dp   = CvDescriptor("dP", "bar", ValueRange(0, 4), CvKind.UpperLimit, Map("PT1" -> 1.0, "PT2" -> -1.0))
  private val cvs  = Vector(ft2, dp)
  private val p1   = VariableDescriptor("P1", VariableKind.MV, "%", ValueRange(0, 100), 60, Some(10.0))
  private val mvs  = Vector(p1)
  private val model: AnyRef = Vector("a model")
  private val settings = MonitorSettings(window = 4, margin = 0.5)

  /** The window's score: the mean absolute FT2 error, for a test that reads plainly. */
  private def score(t: Trajectory): Double = t.y.zip(t.sp).map((y, s) => math.abs(y(0) - s(0))).sum / t.y.size

  private def cycle(ft2: Double, pump: Double = 60, dP: Double = 1.0) = MonitorSample(Vector(ft2, dP), Vector(pump), Vector(0.5, 1.8))

  /** Runs `samples` through a monitor promised `promised`; the verdicts given. */
  private val tuned = ParameterValues(Map("np" -> ParameterValue.Integer(20)))

  private def run(promised: Double, samples: Vector[Option[MonitorSample]], excused: Int => Option[String] = _ => None,
                  on: Int => Option[AnyRef] = _ => Some(model), values: Int => ParameterValues = _ => tuned): Vector[Verdict] =
    samples.zipWithIndex.foldLeft((Monitor().promised(Promise(promised, model, tuned)), Vector.empty[Verdict])) {
      case ((m, said), (s, k)) =>
        val (next, verdict) = m.observe(s.toRight("no values"), excused(k), on(k), values(k), cvs, mvs, settings, score)
        (next, said ++ verdict)
    }._2

  "The performance monitor" should "judge each full window against the promise, by the margin" in {
    val fine     = run(0.1, Vector.fill(4)(Some(cycle(0.6))))
    val degraded = run(0.1, Vector.fill(4)(Some(cycle(0.7))))
    assert(fine.size == 1 && fine.head.isInstanceOf[Verdict.Fine], fine)
    assert(degraded.size == 1 && degraded.head.isInstanceOf[Verdict.Degraded], degraded)
    assert(run(0.1, Vector.fill(8)(Some(cycle(0.7)))).size == 2, "a fresh window after each verdict")
    assert(run(0.1, Vector.fill(3)(Some(cycle(0.7)))).isEmpty, "no verdict before the window is full")
  }

  it should "excuse a window with an MV at a range bound, a limit active, or a cycle that does not count" in {
    val saturated = run(0.1, Vector(Some(cycle(0.7)), Some(cycle(0.7, pump = 100)), Some(cycle(0.7)), Some(cycle(0.7))))
    assert(saturated == Vector(Verdict.Excused("P1 saturated")), saturated)
    val parked = run(0.1, Vector.fill(4)(Some(cycle(0.51, pump = 100))))
    assert(parked.size == 1 && parked.head.isInstanceOf[Verdict.Fine], s"an MV parked at a bound, the CVs held: $parked")
    val limited = run(0.1, Vector.fill(3)(Some(cycle(0.7))) :+ Some(cycle(0.7, dP = 1.79)))
    assert(limited == Vector(Verdict.Excused("dP at its limit")), limited)
    val manual = run(0.1, Vector.fill(4)(Some(cycle(0.7))), excused = k => Option.when(k == 0)("in Manual"))
    assert(manual == Vector(Verdict.Excused("in Manual")), manual)
    val missing = run(0.1, Vector(None) ++ Vector.fill(3)(Some(cycle(0.7))))
    assert(missing.size == 1 && missing.head.isInstanceOf[Verdict.Excused], missing)
    val next = run(0.1, Vector(Some(cycle(0.7, pump = 0))) ++ Vector.fill(7)(Some(cycle(0.7))))
    assert(next.size == 2 && next(1).isInstanceOf[Verdict.Degraded], "the excuse ends with its window")
  }

  it should "keep no sample of a window already excused, counting its cycles still (AIACE F_0231)" in {
    val start = Monitor().promised(Promise(0.1, model, tuned))
    val after = Vector(Some(cycle(0.7, pump = 100)), Some(cycle(0.7)), Some(cycle(0.7))).foldLeft(start) { (m, s) =>
      m.observe(s.toRight("no values"), None, Some(model), tuned, cvs, mvs, settings, score)._1
    }
    val kept = (after.cycles, after.samples.size, after.excuse)
    assert(kept == (3, 0, Some("P1 saturated")), kept)
  }

  it should "say nothing without a promise, or once the model it was made on is replaced" in {
    val none = Vector.fill(8)(Some(cycle(0.7))).foldLeft((Monitor(), 0)) { case ((m, n), s) =>
      val (next, v) = m.observe(s.toRight("no values"), None, Some(model), tuned, cvs, mvs, settings, score)
      (next, n + v.size)
    }
    assert(none._2 == 0)
    val replaced = run(0.1, Vector.fill(8)(Some(cycle(0.7))), on = k => if k < 2 then Some(model) else Some(Vector("another")))
    assert(replaced.isEmpty, replaced)
    val other = ParameterValues(Map("np" -> ParameterValue.Integer(30), "nc" -> ParameterValue.Integer(5)))
    val retuned = run(0.1, Vector.fill(4)(Some(cycle(0.7))), values = k => if k == 2 then other else tuned)
    assert(retuned == Vector(Verdict.Excused("the tuning in force is not the one autotuning scored")), retuned)
    val more = ParameterValues(tuned.byName + ("nc" -> ParameterValue.Integer(5)))
    assert(run(0.1, Vector.fill(4)(Some(cycle(0.7))), values = _ => more).head.isInstanceOf[Verdict.Degraded],
           "only the tuned parameters are compared")
  }

  "A sample" should "be made of every value, finite, or say which it lacks" in {
    val pv = Values.of("FT2" -> 0.6, "PT1" -> 2.0, "PT2" -> 0.5)
    val sp = Values.of("FT2" -> 0.5, "dP" -> 1.8)
    assert(Monitor.sample(cvs, mvs, pv, sp, Values.of("P1" -> 60)) == Right(MonitorSample(Vector(0.6, 1.5), Vector(60), Vector(0.5, 1.8))))
    assert(Monitor.sample(cvs, mvs, pv, sp, Values.empty) == Left("no value of P1"))
    assert(Monitor.sample(cvs, mvs, pv, Values.of("FT2" -> Double.NaN, "dP" -> 1.8), Values.of("P1" -> 60)) ==
           Left("no value of the setpoint or limit FT2"))
    // A limit without a value is no limit.
    assert(Monitor.sample(cvs, mvs, pv, Values.of("FT2" -> 0.5), Values.of("P1" -> 60)).map(_.sp) ==
           Right(Vector(0.5, Double.PositiveInfinity)))
    assert(Monitor.sample(cvs, mvs, pv, Values.empty, Values.of("P1" -> 60), Map("FT2" -> 0.4)).map(_.sp) ==
           Right(Vector(0.4, Double.PositiveInfinity)), "the configuration's setpoint where the cycle gives none")
    // AIACE F_0225: a value not finite is none - the configuration's takes its place; a setpoint is never infinite.
    val p1 = Values.of("P1" -> 60)
    assert(Monitor.sample(cvs, mvs, pv, Values.of("FT2" -> Double.NaN), p1, Map("FT2" -> 0.4)).map(_.sp) ==
           Right(Vector(0.4, Double.PositiveInfinity)), "a NaN setpoint falls back on the configuration's")
    assert(Monitor.sample(cvs, mvs, pv, Values.of("FT2" -> Double.PositiveInfinity), p1) ==
           Left("no value of the setpoint or limit FT2"), "an infinite setpoint is none")
    assert(Monitor.sample(cvs, mvs, pv, Values.of("FT2" -> 0.5, "dP" -> Double.NaN), p1, Map("dP" -> 1.7)).map(_.sp) ==
           Right(Vector(0.5, 1.7)), "a NaN limit falls back on the configuration's")
    assert(Monitor.sample(cvs, mvs, pv, Values.of("FT2" -> 0.5), p1, Map("FT2" -> Double.NaN, "dP" -> Double.NegativeInfinity))
             .map(_.sp) == Right(Vector(0.5, Double.PositiveInfinity)), "a default not finite is none: the limit is no limit")
  }

