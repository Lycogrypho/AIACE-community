package it.grypho.scala.aiace
package contract

import org.scalatest.flatspec.AnyFlatSpec

class CvDescriptorSpec extends AnyFlatSpec:

  private val dP = CvDescriptor("dP", "bar", ValueRange(0, 4), CvKind.UpperLimit, Map("PT1" -> 1.0, "PT2" -> -1.0))

  "A CV" should "be the combination of PVs it declares (dP = PT1 - PT2, AIACE Q17)" in {
    assert(dP.value(Values.of("PT1" -> 0.56, "PT2" -> 0.06, "FT2" -> 0.5)).map(v => math.abs(v - 0.5) < 1e-12)
             .contains(true))
  }

  it should "have no value when a PV it reads is missing" in {
    assert(dP.value(Values.of("PT1" -> 0.56)).isEmpty)
  }

  it should "pass its check with terms and refuse it without" in {
    assert(CvDescriptor.check(dP) == Right(dP))
    assert(CvDescriptor.check(dP.copy(terms = Map.empty)) == Left(DescriptorFailure.NoTerms("dP")))
    assert(CvDescriptor.check(dP.copy(range = ValueRange(1, 0))).isLeft)
  }

  it should "travel under its own name, or a within CV under its two limits' (AIACE F_0162)" in {
    val band = dP.copy(kind = CvKind.Within)
    assert(dP.references == Vector("dP") && band.references == Vector("dP.lower", "dP.upper"))
    assert(dP.copy(kind = CvKind.Setpoint).references == Vector("dP"))
  }

  it should "be bounded, and exceed its limits, by its kind (AIACE F_0162)" in {
    val at  = Map("dP" -> 2.0, "dP.lower" -> 1.0, "dP.upper" -> 3.0).get
    val inf = Double.PositiveInfinity
    val band = dP.copy(kind = CvKind.Within)
    assert(dP.bounds(at) == (-inf, 2.0) && dP.copy(kind = CvKind.LowerLimit).bounds(at) == (2.0, inf))
    assert(band.bounds(at) == (1.0, 3.0) && dP.copy(kind = CvKind.Setpoint).bounds(at) == (-inf, inf))
    assert(dP.excess(2.5, at) == 0.5 && dP.excess(1.5, at) == 0.0)
    assert(band.excess(0.5, at) == 0.5 && band.excess(3.25, at) == 0.25 && band.excess(2.0, at) == 0.0)
    assert(band.bounds(Map("dP.upper" -> 3.0).get) == (-inf, 3.0))
    assert(dP.copy(kind = CvKind.Setpoint).excess(9.0, at) == 0.0)
  }

  "Values" should "be read and updated by name" in {
    val v = Values.of("FT1" -> 4.0)
    assert(v.get("FT1").contains(4.0) && v.get("FT2").isEmpty)
    assert(v.updated("FT2", 0.5).names == Set("FT1", "FT2"))
    assert(Values.empty.names.isEmpty)
  }
