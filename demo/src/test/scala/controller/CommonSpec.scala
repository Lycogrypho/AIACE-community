package it.grypho.scala.aiace
package controller

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

class CommonSpec extends AnyFlatSpec:


  "The readers" should "read a name the set lacks as NaN, 0 or false" in {
    import Common.*
    val v = ParameterValues(Map("a" -> ParameterValue.Real(1.5), "n" -> ParameterValue.Integer(7), "f" -> ParameterValue.Flag(true)))
    assert(v.number("a") == 1.5 && v.count("n") == 7 && v.on("f"))
    assert(v.number("x").isNaN && v.count("x") == 0 && !v.on("x"))
  }

  "Clipping" should "bring each MV within its range" in {
    val mvs = simulation.Fixtures.kind.mvs
    val v   = Common.clipped(mvs, mvs.map(d => d.range.hi + 1).updated(0, mvs(0).range.lo - 1))
    assert(v.get(mvs(0).name).contains(mvs(0).range.lo) && mvs.drop(1).forall(d => v.get(d.name).contains(d.range.hi)))
  }

  private def pidKind = pid.PidKind(app.Controllers.ufTestPid)
  // A spec less its description, which each kind words for its own experiments.
  private def shape(s: ParameterSpec) = (s.name, s.unit, s.kind, s.default)

  "The PID" should "list Learn's, time-shared Hybrid's and autotuning's shared parameters whole and in order (AIACE F_0143, AIACE F_0203)" in {
    val slices = Vector(identify.LearnSettings.specs(""), identify.RelearnSettings.specs("", ""), tune.AutotuneSettings.specs("", ""))
    val held   = slices.map(s => pidKind.parameters.specs.map(shape).containsSlice(s.map(shape)))
    assert(held.forall(identity), held)
  }

  it should "read their defaults into the shared settings (AIACE F_0203)" in {
    assert(pidKind.learnSettings(ParameterValues.empty) == identify.LearnSettings(10, 4, 600, 0.025))
    assert(pidKind.autotuneSettings(ParameterValues.empty) ==
             tune.AutotuneSettings(300, tune.ScoreWeights(1, 0.1, 100, 0.5, 0.5), afterLearn = true, afterSwap = false))
  }

  it should "learn and re-learn in no fewer cycles than identification needs (AIACE F_0203)" in {
    val minima = pidKind.parameters.specs.filter(s => s.name == "learn_cycles" || s.name == "hybrid_cycles").map(_.kind).collect {
      case ParameterKind.Integer(min, _) => min
    }
    assert(minima.size == 2 && minima.forall(_ == identify.Identification.MinCycles), minima)
  }

  it should "monitor over 500 cycles with a 50 % margin (AIACE F_0203)" in {
    val uf = simulation.Fixtures.kind
    pidKind.bind(uf.mvs, uf.pvs, ParameterValues.empty) match
      case Right(t: tune.Tunable) => assert(t.monitorSettings(ParameterValues.empty) == tune.MonitorSettings(500, 0.5))
      case other                  => fail(other.toString)
  }

  "A number in a message" should "read the same in every locale (AIACE F_0195)" in {
    val ok = Common.decimal("%.4g", 0.42161) == "0.4216" && Common.decimal("%.3f", -1234.5) == "-1234.500"
    assert(ok)
  }
