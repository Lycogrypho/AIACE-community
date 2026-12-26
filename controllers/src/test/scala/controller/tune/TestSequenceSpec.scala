package it.grypho.scala.aiace
package controller
package tune

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

class TestSequenceSpec extends AnyFlatSpec:

  private val cvs = Vector(
    CvDescriptor("FT2", "m3/h", ValueRange(0, 2), CvKind.Setpoint, Map("FT2" -> 1.0)),
    CvDescriptor("FT1", "m3/h", ValueRange(0, 8), CvKind.Setpoint, Map("FT1" -> 1.0)),
    CvDescriptor("dP", "bar", ValueRange(0, 4), CvKind.UpperLimit, Map("PT1" -> 1.0, "PT2" -> -1.0)),
    CvDescriptor("T", "C", ValueRange(0, 100), CvKind.Within, Map("T" -> 1.0)))
  private val sp = Values(Map("FT2" -> 0.5, "FT1" -> 7.9, "dP" -> 1.8, "T.lower" -> 20.0, "T.upper" -> 30.0))

  "The edge's test sequence" should "hold every reference at its value, then step each setpoint CV up, down and back (AIACE F_0172)" in {
    val s = TestSequence.of(cvs, sp, fraction = 0.05, hold = 60).fold(fail(_), identity)
    assert(s.cycles == 60 * (1 + 3 * 2) && s.offsets.isEmpty)
    val start = s.setpoints.filter(_.cycle == 0).map(p => p.cv -> p.value).toMap
    assert(start == sp.byName)
    val steps = s.setpoints.filter(_.cycle > 0)
    // FT1 at 7.9 of 8: stepped up to its range's top, down by the full fraction.
    val expected = Vector((60, "FT2", 0.6), (120, "FT2", 0.4), (180, "FT2", 0.5), (240, "FT1", 8.0), (300, "FT1", 7.5),
                          (360, "FT1", 7.9))
    val same = steps.size == expected.size &&
      steps.zip(expected).forall((p, e) => p.cycle == e._1 && p.cv == e._2 && math.abs(p.value - e._3) < 1e-12)
    assert(same, steps)
  }

  it should "step only the setpoint CVs with a value, and refuse when none has one" in {
    val partial = TestSequence.of(cvs, Values(Map("FT1" -> 4.0, "dP" -> 1.8)), 0.05, 10).fold(fail(_), identity)
    assert(partial.cycles == 40 && partial.setpoints.filter(_.cycle > 0).forall(_.cv == "FT1"))
    assert(TestSequence.of(cvs, Values(Map("dP" -> 1.8)), 0.05, 10).isLeft)
    assert(TestSequence.of(cvs, sp, 0.0, 10).isLeft && TestSequence.of(cvs, sp, 0.05, 0).isLeft)
  }

  "Self-started autotuning" should "follow its flags, and wait while adaptation is not allowed (AIACE decision E5)" in {
    val s = AutotuneSettings(10, ScoreWeights(1, 0.1, 100, 0.5, 0.5), afterLearn = true, afterSwap = false)
    assert(s.selfStarted(identified = true, swapped = false, adaptation = true))
    assert(!s.selfStarted(identified = true, swapped = false, adaptation = false))
    assert(!s.selfStarted(identified = false, swapped = true, adaptation = true))
    assert(s.copy(afterSwap = true).selfStarted(identified = false, swapped = true, adaptation = true))
    assert(!s.selfStarted(identified = false, swapped = false, adaptation = true))
  }

  "Autotuning as a job" should "run in the autotuning lane and carry what the search found" in {
    val found = Autotuned(ParameterValues(Map("np" -> ParameterValue.Integer(25))), 2.0, 1.0, 3, converged = true)
    val tunable = new Tunable:
      def tunedOn: Option[AnyRef] = None
      def autotuneSettings(values: ParameterValues): AutotuneSettings =
        AutotuneSettings(3, ScoreWeights(1, 0.1, 100, 0.5, 0.5), afterLearn = true, afterSwap = false)
      def autotune(values: ParameterValues, script: TuningScript, noise: Double, seed: Long,
                   settings: AutotuneSettings): Either[String, Autotuned] =
        Either.cond(script.cycles > 0, found, "an empty test case")
      def monitorSettings(values: ParameterValues): MonitorSettings = MonitorSettings(10, 0.5)
      def monitorScore(t: Trajectory, values: ParameterValues): Double = 0.0
      def modelDoubt: Option[String] = None
      def defaultSetpoints: Map[String, Double] = Map.empty
    val settings = tunable.autotuneSettings(ParameterValues.empty)
    val job = tunable.autotuneJob(7, ParameterValues.empty, TuningScript(10, Vector.empty, Vector.empty), 0.0, 1L, settings)
    assert(job.id == 7 && job.lane == JobLane.Autotune)
    assert(Job.run(job) == JobResult(7, Right(Tunable.Outcome(found))))
    val empty = tunable.autotuneJob(8, ParameterValues.empty, TuningScript(0, Vector.empty, Vector.empty), 0.0, 1L, settings)
    assert(Job.run(empty).outcome.left.exists(_.contains("an empty test case")))
  }
