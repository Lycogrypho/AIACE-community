package it.grypho.scala.aiace
package app

import testkit.Rig
import org.scalatest.flatspec.AnyFlatSpec
import simulation.Scenario

class TuningSpec extends AnyFlatSpec:

  // The PID's: a test case holds setpoints and offsets only, which every kind's context reads alike.
  private val context = Scenarios.shippedContexts.flatMap(_.toMap.get("pid").toRight("no PID")).fold(e => fail(e), identity)

  private def scenario(events: String): Scenario =
    Scenario.load(s"""{"format": 1, "name": "t", "description": "", "events": [$events]}""", context)
      .fold(fs => fail(fs.mkString("; ")), identity)

  "The shipped tuning-test" should "convert into autotuning's test case" in {
    val s = Scenarios.text(Tuning.ScenarioId).flatMap(t => Scenario.load(t, context).left.map(_.mkString("; ")))
    // The same test case the controller's own suites run, written once (Rig.tuningTest).
    assert(s.flatMap(Tuning.script(_, context.cvs)) == Right(Rig.tuningTest))
  }

  "A PV offset" should "reach every CV that combines the PV, with its coefficient" in {
    val s = scenario("""{"at": 5, "offset": {"PT2": 0.1}}, {"at": 9, "offset": {"PT1": 0.3}}, {"at": 10, "stop": true}""")
    val offsets = Tuning.script(s, context.cvs).map(_.offsets)
    assert(offsets.exists(o => o.size == 2 && o(0).cycle == 5 && o(0).cv == "dP" && math.abs(o(0).value + 0.1) < 1e-12 &&
                               o(1).cycle == 9 && math.abs(o(1).value - 0.2) < 1e-12), offsets)
  }

  "A scenario" should "be refused as a test case if it does not stop, or holds more than setpoints and offsets" in {
    assert(Tuning.script(scenario("""{"at": 0, "sp": {"FT2": 0.5}}"""), context.cvs).left.exists(_.contains("does not stop")))
    val moded = scenario("""{"at": 0, "mode": "Learn"}, {"at": 10, "stop": true}""")
    assert(Tuning.script(moded, context.cvs).left.exists(_.contains("setpoints and offsets only")))
  }
