package it.grypho.scala.aiace
package controller
package identify

import it.grypho.scala.leonardo.control.ArxMimoModel
import it.grypho.scala.leonardo.core._MatrixValue
import org.scalatest.flatspec.AnyFlatSpec

class StepResponseSpec extends AnyFlatSpec:

  private def matrix(rows: Int, cols: Int, values: Double*) = _MatrixValue(rows, cols, values.toArray)

  // y[k] = a y[k-1] + b u[k-nk]: steady gain b / (1 - a).
  private def first(a: Double, b: Double, nk: Int) = ArxModel(ArxMimoModel(Vector(matrix(1, 1, a)), Vector(matrix(1, 1, b))), nk)

  "A step response" should "start at rest and answer first at the delay (AIACE F_0111)" in {
    val r = StepResponse.of(first(0.5, 0.5, 2), 0, 6).map(_(0))
    assert(r.size == 7 && r.take(2).forall(_ == 0.0))
    assert(r(2) == 0.5 && r(3) == 0.75 && r(4) == 0.875)
  }

  it should "step one MV alone" in {
    // Two CVs, two MVs, no dynamics: y = B u, CV i from MV j is B(i, j).
    val m = ArxModel(ArxMimoModel(Vector.empty, Vector(matrix(2, 2, 1.0, 2.0, 3.0, 4.0))), 1)
    assert(StepResponse.of(m, 1, 3).last == Vector(2.0, 4.0))
  }

  "The steady gains" should "be read off settled responses, CV by MV" in {
    val m = ArxModel(ArxMimoModel(Vector(matrix(2, 2, 0.5, 0, 0, 0.8)), Vector(matrix(2, 2, 0.5, 1.0, 0.2, 0.1))), 1)
    val g = StepResponse.gains(m, 200).getOrElse(fail("not settled"))
    val expected = Vector(Vector(1.0, 2.0), Vector(1.0, 0.5))
    assert(g.flatten.zip(expected.flatten).forall((x, e) => math.abs(x - e) < 1e-9), g)
  }

  they should "be refused when a response has not settled" in {
    assert(StepResponse.gains(first(0.999, 0.001, 1), 50).isEmpty)
    assert(StepResponse.gains(first(1.01, 0.1, 1), 200).isEmpty)
  }
