package it.grypho.scala.aiace
package controller
package tune

import contract.*
import identify.{ArxModel, StepResponse}
import it.grypho.scala.leonardo.control.ArxMimoModel
import it.grypho.scala.leonardo.core._MatrixValue
import org.scalatest.flatspec.AnyFlatSpec

class ArxLoopSpec extends AnyFlatSpec:

  private val model = ArxModel(ArxMimoModel(Vector(_MatrixValue(1, 1, Array(0.5))), Vector(_MatrixValue(1, 1, Array(0.5)))), 1)
  private val cv    = CvDescriptor("Y", "", ValueRange(0, 10), CvKind.Setpoint, Map("Y" -> 1.0))
  private val mv    = VariableDescriptor("U", VariableKind.MV, "", ValueRange(0, 100), 50, None)
  private val (y0, u0, n) = (Vector(2.0), Vector(50.0), 8)

  /** A candidate that holds the MV one above where the loop starts, and remembers what it was given. */
  private def run(off: Vector[Vector[Double]], noise: Double, draws: Vector[Double], failAt: Int = -1) =
    ArxLoop.run[Vector[Vector[Double]]](model, Vector(cv), Vector(mv), y0, u0, Vector.fill(n)(Vector(3.0)), off, noise, draws,
      ParameterValues.empty, Vector.empty,
      (seen, measured, in) =>
        (seen :+ measured, StepOutput(Values(Map("U" -> (u0(0) + 1))), ControllerStatus(if in.cycle == failAt then "x" else "c", None, "", true),
                                      Vector.empty, None)),
      out => out.status.phase == "x")

  private val zeros = Vector.fill(n)(Vector(0.0))

  "The closed loop" should "move the model from where the loop starts as its step response (AIACE Q18)" in {
    val t        = run(zeros, 0, Vector.fill(n)(0.0))
    val response = StepResponse.of(model, 0, n).map(_(0))
    assert(!t.failed && t.y.size == n + 1 && t.u.forall(_ == Vector(51.0)))
    assert(t.y.map(_(0) - y0(0)).zip(response).forall((a, b) => math.abs(a - b) < 1e-12), t.y)
  }

  it should "hold the CVs with the script's offsets, the last one after its end" in {
    val off = Vector.tabulate(n)(k => Vector(if k >= 4 then 0.5 else 0.0))
    val t   = run(off, 0, Vector.fill(n)(0.0))
    val response = StepResponse.of(model, 0, n).map(_(0))
    assert(math.abs(t.y(6)(0) - (y0(0) + response(6) + 0.5)) < 1e-12 && math.abs(t.y(n)(0) - (y0(0) + response(n) + 0.5)) < 1e-12)
  }

  it should "measure with noise of its fraction of each CV's range" in {
    val draws = Vector.fill(n)(1.0)
    var seen  = Vector.empty[Double]
    val t = ArxLoop.run[Unit](model, Vector(cv), Vector(mv), y0, u0, Vector.fill(n)(Vector(3.0)), zeros, 0.01, draws,
      ParameterValues.empty, (),
      (_, measured, _) =>
        seen = seen :+ measured(0)
        ((), StepOutput(Values(Map("U" -> u0(0))), ControllerStatus("c", None, "", true), Vector.empty, None)),
      _ => false)
    assert(!t.failed && seen.forall(m => math.abs(m - (y0(0) + 0.1)) < 1e-12), seen)
  }

  it should "stop at the first failing cycle" in {
    val t = run(zeros, 0, Vector.fill(n)(0.0), failAt = 3)
    assert(t.failed && t.u.size == 3)
  }
