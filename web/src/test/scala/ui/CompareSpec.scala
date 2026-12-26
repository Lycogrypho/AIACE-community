package it.grypho.scala.aiace
package ui

import contract.*
import org.scalatest.flatspec.AnyFlatSpec
import protocol.*

import Fixtures.*

class CompareSpec extends AnyFlatSpec:

  private def series(run: Long, every: Long, values: Vector[Option[Double]]) =
    RunSeries(run, every, values.indices.map(_ * every).toVector,
              Vector(SeriesColumn("FT2", "FT2", "PV", "m3/h", ValueRange(0, 2), values)))

  "The Compare drawer" should "offer the MVs, the PVs and each setpoint, named as the CSV names them (AIACE F_0034)" in {
    val run = runState()
    val offered = Compare.columns(run)
    assert(offered.take(run.mvs.size) == run.mvs.map(_.name))
    assert(run.sp.byName.keys.forall(n => offered.contains(s"${n}_sp")))
  }

  it should "name a run by its id, start, controller, cycles and scenario" in {
    assert(Compare.label(RecordedRun(3, "2026-12-07T10:11:12.345Z", "uf-test", Some("pid"), 900, Some("step"))) ==
      "#3 - 2026-12-07 10:11:12 - pid - 900 cycles - step")
    assert(Compare.label(RecordedRun(4, "2026-12-07T10:11:12Z", "uf-test", None, 0, None)) ==
      "#4 - 2026-12-07 10:11:12 - no controller - 0 cycles")
  }

  it should "ask for the chosen columns, each name encoded" in {
    assert(Compare.seriesUrl(7, Vector("FT2", "FT2_sp", "a b")) == "/api/runs/7/series?names=FT2,FT2_sp,a%20b")
  }

  it should "draw both runs in % of range by cycle from their start, the second dashed, a variable one colour" in {
    val f = Compare.figure(series(1, 1, Vector(Some(0.5), None)), series(2, 3, Vector(Some(1.0), Some(2.0))))
    assert(f.traces.map(t => (t.name, t.dash)) == Vector(("FT2 #1", "solid"), ("FT2 #2", "dash")))
    assert(f.traces(0).y.head == 25.0 && f.traces(0).y(1).isNaN && f.traces(0).hover.head == 0.5)
    assert(f.traces(1).x == Vector(0.0, 3.0) && f.traces(1).y == Vector(50.0, 100.0))
    assert(f.traces.flatMap(_.color).distinct.size == 1 && f.view == ChartView.Overlay)
  }
