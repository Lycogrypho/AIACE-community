package it.grypho.scala.aiace
package ui

import org.scalatest.flatspec.AnyFlatSpec

import Fixtures.*

/** The live P&ID's values (AIACE F_0035): what each variable shows, and which drawings are drawn live. */
class DiagramSpec extends AnyFlatSpec:

  "A live P&ID" should "show the MVs as applied and the PVs as transmitted, in their units" in {
    val s     = PageState.empty.withRun(runState()).fold(message(Vector(cycle(0))))
    val shown = Diagram.readings(s)
    assert(shown.keySet == Set("P1", "FCV2", "FT2", "PT1"), shown)
    assert(shown.get("P1").contains("65.00 %") && shown.get("FCV2").contains("25.00 %"), shown)
    assert(shown.get("FT2").contains("0.5200 m3/h") && shown.get("PT1").exists(_.endsWith(" bar")), shown)
  }

  it should "show nothing before a cycle has run" in {
    assert(Diagram.readings(PageState.empty.withRun(runState())).isEmpty)
  }

  it should "draw an SVG live and any other picture as an image" in {
    assert(Diagram.live(Some("uf-test.svg")))
    assert(!Diagram.live(Some("uf-test.png")) && !Diagram.live(None))
  }
