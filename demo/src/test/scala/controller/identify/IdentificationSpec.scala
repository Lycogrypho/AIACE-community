package it.grypho.scala.aiace
package controller
package identify

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

class IdentificationSpec extends AnyFlatSpec:

  private val cvs = app.Controllers.ufTestPid.cvs

  /** `cycles` cycles of a PRBS-like input through a first-order response, as a Learn of that length records them:
   *  one more record than cycles. */
  private def records(cycles: Int): Vector[Record] =
    val random = java.util.Random(7L)
    val m      = app.Controllers.ufTestPid.mvs.size
    (0 to cycles).foldLeft((Vector.empty[Record], Vector.fill(cvs.size)(0.0))) { case ((acc, y), _) =>
      val u = Vector.fill(m)(if random.nextBoolean() then 1.0 else -1.0)
      (acc :+ Record(u, y), y.map(v => 0.6 * v + 0.05 * u.sum + 0.001 * random.nextGaussian()))
    }._1

  "Identification" should "identify from as few cycles as the schemas allow, and refuse one fewer (AIACE F_0133)" in {
    val least = Identification.identify(records(Identification.MinCycles), cvs)
    assert(least.left.toOption.forall(!_.contains("too few")), least.left.toOption)
    val fewer = Identification.identify(records(Identification.MinCycles - 1), cvs)
    assert(fewer.left.toOption.exists(_.contains("too few")), fewer.map(_._2))
  }

  it should "identify from as many records as Leonardo's order selection takes, and refuse one more, as counted in advance (F_0018)" in {
    val (p, m) = (cvs.size, app.Controllers.ufTestPid.mvs.size)
    val most   = Identification.maxRecords(p, m)
    info(s"$p CVs, $m MVs: at most $most records")
    val within = Identification.identify(records(most - 1), cvs)
    assert(within.left.toOption.forall(!_.contains("TooLarge")), within.left.toOption)
    val past = Identification.identify(records(most), cvs)
    assert(past.left.toOption.exists(_.contains("TooLarge")), past.map(_._2))
  }

