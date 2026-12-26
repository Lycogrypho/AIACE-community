package it.grypho.scala.aiace
package controller
package tune

import contract.*

/** Autotuning's test case at the edge (AIACE F_0172, AIACE DesignNotes 13.5 D8): made per controller from the setpoints and limits
 *  in force, where the demonstration plays its shipped `tuning-test`. Autotuning moves nothing on the plant: the test
 *  case drives the closed loop on the identified model.
 */
object TestSequence:

  /** The default step: a fraction of the CV's range - 5 %, as `tuning-test`'s steps on uf-test. */
  val DefaultFraction: Double = 0.05

  /** The default cycles each level is held - `tuning-test`'s steps are 60 to 80 apart. */
  val DefaultHold: Int = 60

  /** The test case: every reference at its value from cycle 0 - a limit CV held at its limit, a band at both - then
   *  each setpoint CV in turn stepped up and down by `fraction` of its range and back, `hold` cycles each, clamped to
   *  its range. A setpoint CV without a value is not stepped.
   *
   *  @param cvs      the controller's CVs, in order
   *  @param sp       the setpoints and limits in force, by reference
   *  @param fraction the step, a fraction of the CV's range in (0, 1]
   *  @param hold     the cycles each level is held, at least 1
   *  @return the test case, or why none can be made
   */
  def of(cvs: Vector[CvDescriptor], sp: Values, fraction: Double = DefaultFraction,
         hold: Int = DefaultHold): Either[String, TuningScript] =
    val stepped = cvs.filter(_.kind == CvKind.Setpoint).flatMap(cv => sp.get(cv.name).map(cv -> _))
    if !(fraction > 0 && fraction <= 1) then Left(s"the step must be a fraction of the range in (0, 1], not $fraction")
    else if hold < 1 then Left(s"each level must be held at least one cycle, not $hold")
    else if stepped.isEmpty then Left("no setpoint CV has a setpoint to step")
    else
      val start = cvs.flatMap(_.references).flatMap(r => sp.get(r).map(ScriptPoint(0, r, _)))
      val steps = stepped.zipWithIndex.flatMap { case ((cv, v), i) =>
        val d          = fraction * cv.range.span
        def clamp(x: Double) = math.max(cv.range.lo, math.min(cv.range.hi, x))
        val t          = hold * (1 + 3 * i)
        Vector(ScriptPoint(t, cv.name, clamp(v + d)), ScriptPoint(t + hold, cv.name, clamp(v - d)), ScriptPoint(t + 2 * hold, cv.name, v))
      }
      Right(TuningScript(hold * (1 + 3 * stepped.size), start ++ steps, Vector.empty))
