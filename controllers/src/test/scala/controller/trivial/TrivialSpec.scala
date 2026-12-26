package it.grypho.scala.aiace
package controller
package trivial

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

class TrivialSpec extends AnyFlatSpec:

  private val mvs = Vector("P1", "FCV2").map(n => VariableDescriptor(n, VariableKind.MV, "%", ValueRange(0, 100), 50, None))
  private val pvs = Vector("PT1", "FT2").map(n => VariableDescriptor(n, VariableKind.PV, "", ValueRange(0, 10), 1, None))
  private def input(mode: Mode = Mode.Control, parameters: ParameterValues = ParameterValues.empty) =
    StepInput(3, Values(Map("PT1" -> 2.0, "FT2" -> 0.5)), Values(Map.empty), Values(Map("P1" -> 40.0, "FCV2" -> 60.0)),
              Station.Auto, mode, parameters)

  "The kind hold" should "propose the applied outputs, and restore from its snapshot (AIACE F_0176)" in {
    val kind = HoldKind(Vector("P1", "FCV2"))
    val c    = kind.bind(mvs, pvs, ParameterValues.empty).fold(f => fail(f.toString), identity)
    val (next, out) = c.step(input())
    assert(out.mv == Values(Map("P1" -> 40.0, "FCV2" -> 60.0)) && out.status.phase == "holding" && c.cvs.isEmpty)
    assert(kind.restore(next.snapshot, mvs, pvs, ParameterValues.empty).map(_.snapshot) == Right(next.snapshot))
    assert(HoldKind(Vector("P9")).bind(mvs, pvs, ParameterValues.empty).isLeft)
    assert(kind.cvKinds.isEmpty && kind.parameters.specs.isEmpty)
  }

  "The kind follow" should "drive each output from its input, scaled and clamped to its range" in {
    val kind = FollowKind(FollowConfig(Vector("P1", "FCV2"), Vector("PT1", "FT2")))
    val values = ParameterValues(Map("source_P1" -> ParameterValue.Choice("PT1"), "gain_P1" -> ParameterValue.Real(10),
                                     "offset_P1" -> ParameterValue.Real(5), "source_FCV2" -> ParameterValue.Choice("FT2"),
                                     "gain_FCV2" -> ParameterValue.Real(1000)))
    val c = kind.bind(mvs, pvs, values).fold(f => fail(f.toString), identity)
    val (_, out) = c.step(input(parameters = values))
    // P1 = 10 * 2 + 5; FCV2 = 1000 * 0.5, clamped to 100.
    assert(out.mv == Values(Map("P1" -> 25.0, "FCV2" -> 100.0)) && out.status.phase == "following")
    val (_, off) = c.step(input(mode = Mode.Off, parameters = values))
    assert(off.mv == Values(Map("P1" -> 40.0, "FCV2" -> 60.0)) && off.status.phase == "off")
  }

  it should "hold an output whose input is not measured, never propose NaN (AIACE F_0235)" in {
    val kind   = FollowKind(FollowConfig(Vector("P1", "FCV2"), Vector("PT1", "FT2")))
    val values = ParameterValues(Map("source_P1" -> ParameterValue.Choice("PT1"), "source_FCV2" -> ParameterValue.Choice("FT2")))
    val c      = kind.bind(mvs, pvs, values).fold(f => fail(f.toString), identity)
    val unmeasured = input(parameters = values).copy(pv = Values(Map("PT1" -> Double.NaN, "FT2" -> Double.PositiveInfinity)))
    val (_, out) = c.step(unmeasured)
    assert(out.mv == Values(Map("P1" -> 40.0, "FCV2" -> 60.0)), out.mv)
  }

  it should "scope its parameters per output, and refuse an input it is not offered" in {
    val kind = FollowKind(FollowConfig(Vector("P1"), Vector("PT9")))
    assert(kind.parameters.specs.map(p => (p.template, p.scope)) ==
             Vector(("source_<mv>", ParameterScope.Mv("P1")), ("gain_<mv>", ParameterScope.Mv("P1")), ("offset_<mv>", ParameterScope.Mv("P1"))))
    assert(kind.bind(mvs, pvs, ParameterValues.empty).isLeft)
    val restored = FollowKind(FollowConfig(Vector("P1"), Vector("PT1"))).restore(
      ujson.Obj("format" -> 1, "kind" -> "hold", "mode" -> "Control"), mvs, pvs, ParameterValues.empty)
    assert(restored.isLeft)
  }
