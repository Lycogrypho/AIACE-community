package it.grypho.scala.aiace
package contract

import org.scalatest.flatspec.AnyFlatSpec

class VariableDescriptorSpec extends AnyFlatSpec:

  private val pump = VariableDescriptor("P1", VariableKind.MV, "%", ValueRange(0, 100), 60, Some(10))
  private val ft2  = VariableDescriptor("FT2", VariableKind.PV, "m3/h", ValueRange(0, 2), 0, None)

  "A descriptor" should "pass its check when well formed" in {
    assert(VariableDescriptor.check(pump) == Right(pump))
    assert(VariableDescriptor.check(ft2) == Right(ft2))
  }

  it should "refuse a name that is not an identifier" in {
    assert(VariableDescriptor.check(ft2.copy(name = "FT 2")) == Left(DescriptorFailure.InvalidName("FT 2")))
    assert(VariableDescriptor.check(ft2.copy(name = "")) == Left(DescriptorFailure.InvalidName("")))
  }

  it should "refuse an empty or reversed range" in {
    assert(VariableDescriptor.check(ft2.copy(range = ValueRange(2, 2))) ==
             Left(DescriptorFailure.EmptyRange("FT2", ValueRange(2, 2))))
    assert(VariableDescriptor.check(ft2.copy(range = ValueRange(2, 0))).isLeft)
  }

  it should "refuse an initial value outside its range" in {
    assert(VariableDescriptor.check(pump.copy(initial = 101)) ==
             Left(DescriptorFailure.InitialOutOfRange("P1", 101, ValueRange(0, 100))))
  }

  it should "take a positive rate limit, or none, on an MV and refuse one elsewhere (AIACE Q11.10, AIACE F_0169)" in {
    assert(VariableDescriptor.check(pump.copy(rate = None)) == Right(pump.copy(rate = None)))
    assert(VariableDescriptor.check(pump.copy(rate = Some(0))) == Left(DescriptorFailure.InvalidRate("P1", 0)))
    assert(VariableDescriptor.check(ft2.copy(rate = Some(1))) == Left(DescriptorFailure.UnexpectedRate("FT2")))
  }

  it should "take a dead-band and a Learn band on an MV only, inside its range (AIACE F_0164)" in {
    val banded = pump.copy(deadBand = 0.5, learnBand = Some(ValueRange(40, 80)))
    assert(VariableDescriptor.check(banded) == Right(banded))
    assert(banded.learnable == ValueRange(40, 80) && pump.learnable == pump.range)
    assert(VariableDescriptor.check(pump.copy(deadBand = -1)) == Left(DescriptorFailure.InvalidDeadBand("P1", -1)))
    assert(VariableDescriptor.check(pump.copy(deadBand = 100)).isLeft)
    assert(VariableDescriptor.check(ft2.copy(deadBand = 0.1)) == Left(DescriptorFailure.InvalidDeadBand("FT2", 0.1)))
    assert(VariableDescriptor.check(pump.copy(learnBand = Some(ValueRange(40, 120)))) ==
             Left(DescriptorFailure.InvalidLearnBand("P1", ValueRange(40, 120))))
    assert(VariableDescriptor.check(pump.copy(learnBand = Some(ValueRange(80, 40)))).isLeft)
    assert(VariableDescriptor.check(ft2.copy(learnBand = Some(ValueRange(0, 1)))).isLeft)
  }

  it should "read a descriptor written before AIACE F_0164 as one without bands" in {
    val old = """{"name":"P1","kind":"MV","unit":"%","range":{"lo":0,"hi":100},"initial":60,"rate":10}"""
    assert(upickle.default.read[VariableDescriptor](old) == pump)
  }

  "A range" should "contain its bounds and report its span" in {
    val r = ValueRange(0, 4)
    assert(r.contains(0) && r.contains(4) && !r.contains(4.0001))
    assert(r.span == 4)
  }
