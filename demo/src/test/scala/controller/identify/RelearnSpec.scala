package it.grypho.scala.aiace
package controller
package identify

import contract.*
import it.grypho.scala.leonardo.core._MatrixValue
import org.scalatest.flatspec.AnyFlatSpec

// Re-learning's rules belong to every kind (AIACE F_0144).
class RelearnSpec extends AnyFlatSpec:

  private val cvs = app.Controllers.ufTestPid.cvs
  private val mvs = app.Controllers.ufTestPid.mvs.flatMap(n => simulation.Fixtures.kind.mvs.find(_.name == n))

  "The re-learn threshold" should "be a multiple of the model's own validation error, or the absolute one without it (AIACE F_0047)" in {
    assert(Relearn.threshold(quality = Some(0.008), ratio = 1.1, absolute = 0.05, floor = 0.003) == 1.1 * 0.008)
    assert(Relearn.threshold(quality = None, ratio = 1.1, absolute = 0.05, floor = 0.003) == 0.05)
  }

  it should "never fall below the floor, which a run without noise needs (AIACE F_0086)" in {
    // valve-wear without noise (ValveWearSpec): a re-learnt model's validation error 9.0e-4 put the limit at 9.9e-4,
    // and a window at 1.24e-3 re-learnt with nothing changed; the wear itself showed as 6.2e-3.
    assert(Relearn.threshold(quality = Some(9.0e-4), ratio = 1.1, absolute = 0.05, floor = 0.003) == 0.003)
    assert(Relearn.threshold(quality = Some(9.0e-4), ratio = 1.1, absolute = 0.05, floor = 0.0) == 1.1 * 9.0e-4)
    // The default sits between the two, and below every noisy run's limit (6.8e-3 at 0.5 % noise).
    val floor = RelearnSettings.from(ParameterSchema(RelearnSettings.specs("", "")).defaults).floor
    assert(floor > 1.24e-3 && floor < 6.2e-3, floor)
  }

  "A candidate model" should "replace the old only when it predicts the validation data better" in {
    assert(Relearn.accept(oldError = 0.03, newError = 0.01))
    assert(!Relearn.accept(oldError = 0.01, newError = 0.03))
    assert(!Relearn.accept(oldError = 0.02, newError = 0.02))
  }

  "The trust region" should "refuse a candidate whose significant gain flips sign or strays past the factor, and nothing less (AIACE F_0084)" in {
    // Each row's gains in the ratio 1 : 2 : 3, all significant.
    def matrix(f: (Int, Int) => Double) = _MatrixValue(cvs.size, mvs.size, Array.tabulate(cvs.size * mvs.size)(k => f(k / mvs.size, k % mvs.size)))
    val anchor = matrix((_, j) => 0.01 * (1 + j))
    def shifted(i: Int, j: Int, f: Double) = matrix((r, c) => anchor(r, c) * (if r == i && c == j then f else 1.0))
    assert(Relearn.implausible(anchor, anchor, cvs, mvs).isEmpty)
    assert(Relearn.implausible(shifted(0, 2, 0.8 * Relearn.Stray), anchor, cvs, mvs).isEmpty)
    val flipped = Relearn.implausible(shifted(0, 2, -1.0), anchor, cvs, mvs)
    assert(flipped.exists(_.contains(s"${cvs(0).name} from ${mvs(2).name}")), flipped)
    assert(Relearn.implausible(shifted(1, 1, 1.2 * Relearn.Stray), anchor, cvs, mvs).nonEmpty)
    assert(Relearn.implausible(shifted(1, 1, 1 / (1.2 * Relearn.Stray)), anchor, cvs, mvs).nonEmpty)
    // A gain under Significant of its row's largest may do as it likes: its sign is noise.
    val small = matrix((r, c) => if c == 0 then 1e-5 else anchor(r, c))
    assert(Relearn.implausible(matrix((r, c) => if c == 0 then -1e-5 else anchor(r, c)), small, cvs, mvs).isEmpty)
  }
