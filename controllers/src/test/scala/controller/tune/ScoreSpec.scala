package it.grypho.scala.aiace
package controller
package tune

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

class ScoreSpec extends AnyFlatSpec:

  private val sp  = CvDescriptor("Y", "", ValueRange(0, 10), CvKind.Setpoint, Map("Y" -> 1.0))
  private val hi  = CvDescriptor("H", "", ValueRange(0, 4), CvKind.UpperLimit, Map("H" -> 1.0))
  private val mv  = VariableDescriptor("U", VariableKind.MV, "", ValueRange(0, 100), 50, None)
  private val none = ScoreWeights(0, 0, 0, 0, 0)

  private def score(t: Trajectory, w: ScoreWeights, cvs: Vector[CvDescriptor] = Vector(sp)) =
    Score.score(t, cvs, Map.empty, Vector(mv), w, settleUnit = 1)
  private def near(a: Double, b: Double) = math.abs(a - b) < 1e-12

  // A setpoint step 0 -> 5 at cycle 1, met with one cycle at 6 before it settles.
  private val step = Trajectory(Vector(0.0, 6, 5, 5, 5).map(Vector(_)), Vector.fill(5)(Vector(50.0)),
                                Vector(0.0, 5, 5, 5, 5).map(Vector(_)), failed = false)

  "The score" should "be infinite for a failed or empty trajectory (AIACE Q18)" in {
    assert(score(step.copy(failed = true), ScoreWeights(1, 1, 1, 1, 1)).isPosInfinity)
    assert(score(Trajectory(Vector.empty, Vector.empty, Vector.empty, failed = false), ScoreWeights(1, 1, 1, 1, 1)).isPosInfinity)
  }

  it should "be zero for a loop on its setpoint without moves" in {
    val still = Trajectory(Vector.fill(4)(Vector(5.0)), Vector.fill(4)(Vector(50.0)), Vector.fill(4)(Vector(5.0)), failed = false)
    assert(score(still, ScoreWeights(1, 1, 1, 1, 1)) == 0.0)
  }

  it should "count tracking in units of the largest setpoint step, per cycle (AIACE F_0048)" in {
    assert(near(score(step, none.copy(tracking = 1)), math.pow(1.0 / 5, 2) / 5))
  }

  it should "count overshoot as a fraction of the step, and settling in its unit of cycles" in {
    assert(near(score(step, none.copy(overshoot = 1)), 0.2))
    assert(near(score(step, none.copy(settling = 1)), 1.0))
  }

  it should "count move effort in ranges and a limit's excess in ranges" in {
    val moves = step.copy(u = Vector(50.0, 60, 60, 60, 60).map(Vector(_)))
    assert(near(score(moves, none.copy(move = 1)), math.pow(0.1, 2) / 5))
    // The upper limit 2 exceeded by 0.4 (a tenth of its range) in every cycle.
    val over = Trajectory(Vector.fill(3)(Vector(2.4)), Vector.fill(3)(Vector(50.0)), Vector.fill(3)(Vector(2.0)), failed = false)
    assert(near(score(over, none.copy(constraint = 1), Vector(hi)), 0.01))
    assert(score(over.copy(y = Vector.fill(3)(Vector(1.9))), none.copy(constraint = 1), Vector(hi)) == 0.0)
  }

  it should "count a within CV's excess outside its band, on either side, from its two references (AIACE F_0162)" in {
    val band = CvDescriptor("W", "", ValueRange(0, 4), CvKind.Within, Map("W" -> 1.0))
    // The band 1..3 (W.lower, W.upper): 0.4 above it, 0.4 below it - a tenth of the range either way - or inside.
    def held(y: Double) = Trajectory(Vector.fill(3)(Vector(y)), Vector.fill(3)(Vector(50.0)), Vector.fill(3)(Vector(1.0, 3.0)), failed = false)
    assert(near(score(held(3.4), none.copy(constraint = 1), Vector(band)), 0.01))
    assert(near(score(held(0.6), none.copy(constraint = 1), Vector(band)), 0.01))
    assert(score(held(2.0), ScoreWeights(1, 1, 1, 1, 1), Vector(band)) == 0.0)
  }
