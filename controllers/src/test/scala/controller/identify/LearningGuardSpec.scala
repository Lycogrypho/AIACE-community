package it.grypho.scala.aiace
package controller
package identify

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

class LearningGuardSpec extends AnyFlatSpec:

  private val upper = CvDescriptor("H", "", ValueRange(0, 10), CvKind.UpperLimit, Map("H" -> 1.0))
  private val band  = CvDescriptor("W", "", ValueRange(0, 10), CvKind.Within, Map("W" -> 1.0))

  "The learning guard" should "pause at an upper limit, and clear only under it by the hysteresis (AIACE O31)" in {
    val limits = Map("H" -> 5.0)
    assert(LearningGuard.check(Vector(upper), limits, Vector(5.5), 0.1) == (true, false))
    assert(LearningGuard.check(Vector(upper), limits, Vector(4.5), 0.1) == (false, false))
    assert(LearningGuard.check(Vector(upper), limits, Vector(3.5), 0.1) == (false, true))
  }

  it should "guard a within CV on both sides of its band, by its references (AIACE F_0162)" in {
    val limits = Map(CvDescriptor.lowerOf("W") -> 2.0, CvDescriptor.upperOf("W") -> 8.0)
    assert(LearningGuard.check(Vector(band), limits, Vector(8.5), 0.1) == (true, false))
    assert(LearningGuard.check(Vector(band), limits, Vector(1.5), 0.1) == (true, false))
    assert(LearningGuard.check(Vector(band), limits, Vector(2.5), 0.1) == (false, false))
    assert(LearningGuard.check(Vector(band), limits, Vector(5.0), 0.1) == (false, true))
    // One side alone: the other is free.
    val onlyUpper = Map(CvDescriptor.upperOf("W") -> 8.0)
    assert(LearningGuard.check(Vector(band), onlyUpper, Vector(0.5), 0.1) == (false, true))
    assert(LearningGuard.check(Vector(band), Map("W" -> 8.0), Vector(9.0), 0.1) == (false, true), "the CV's own name is no limit of a band")
  }
