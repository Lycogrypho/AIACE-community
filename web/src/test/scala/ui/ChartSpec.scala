package it.grypho.scala.aiace
package ui

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

import scala.scalajs.js

import Fixtures.*

class ChartSpec extends AnyFlatSpec:

  private val window = Vector(cycle(0), cycle(1))

  "A value" should "read in % of its range" in {
    assert(Chart.percent(0.5, ValueRange(0, 2)) == 25.0)
    assert(Chart.percent(-1, ValueRange(-2, 2)) == 25.0)
  }

  "The overlay" should "draw every variable in % of its range, with hover in engineering units" in {
    val ts = Chart.traces(runState(), window, ChartView.Overlay)
    val ft2 = ts.find(_.name == "FT2").getOrElse(fail("no FT2"))
    assert(ft2.y == Vector(25.0, 25.0) && ft2.x == Vector(1.0, 2.0))
    assert(ft2.hover == Vector(0.5, 0.5) && ft2.unit == "m3/h")
    assert(Chart.hoverTemplate(ft2, ChartView.Overlay) == "FT2 %{customdata:.4g} m3/h<extra></extra>")
    assert(ts.forall(_.axis == 1))
  }

  it should "draw the transmitted PV faint, the setpoint dashed, the commanded MV dash-dotted" in {
    val ts = Chart.traces(runState(), window, ChartView.Overlay)
    assert(ts.find(_.name == "FT2 transmitted").exists(t => t.opacity < 1 && t.y.headOption.contains(26.0)))
    assert(ts.find(_.name == "FT2 setpoint").exists(t => t.dash == "dash" && t.y.headOption.contains(30.0)))
    assert(ts.find(_.name == "FCV2 commanded").exists(_.dash == "dashdot"))
  }

  it should "draw the controller's proposed MVs, dotted, in Manual only (AIACE Q24)" in {
    assert(Chart.traces(runState(Station.Manual), window, ChartView.Overlay).exists(t => t.name == "FCV2 proposed" && t.dash == "dot"))
    assert(!Chart.traces(runState(Station.Auto), window, ChartView.Overlay).exists(_.name.endsWith("proposed")))
    // An MV in manual in Auto (AIACE F_0032): its proposal alone, the others follow the controller.
    val held = Chart.traces(runState(Station.Auto).copy(manualMvs = Vector("FCV2")), window, ChartView.Overlay).filter(_.name.endsWith("proposed"))
    assert(held.map(_.name) == Vector("FCV2 proposed"))
  }

  "Small multiples" should "give each variable its own axis, in engineering units" in {
    val ts = Chart.traces(runState(), window, ChartView.SmallMultiples)
    assert(ts.map(_.axis).distinct.size == mvs.size + pvs.size)
    assert(ts.find(_.name == "FT2").exists(_.y == Vector(0.5, 0.5)))
    assert(ts.find(_.name == "FT2 transmitted").map(Chart.hoverTemplate(_, ChartView.SmallMultiples))
             .contains("FT2 %{y:.4g} m3/h<extra></extra>"))
    // The setpoint shares its PV's axis.
    assert(ts.find(_.name == "FT2 setpoint").map(_.axis) == ts.find(_.name == "FT2").map(_.axis))
  }

  it should "draw the time axis under the bottom plot, not under the top one (AIACE F_0050)" in {
    val f = Chart.figure(PageState.empty.withRun(runState()).fold(message(window)).copy(view = ChartView.SmallMultiples))
    val n = Chart.traces(runState(), window, ChartView.SmallMultiples).map(_.axis).max
    assert(f.exists(_.layout("xaxis").obj.get("anchor").exists(_.str == s"y$n")), f.map(_.layout("xaxis")))
    assert(f.exists(_.layout(s"yaxis$n")("domain")(0).num < 0.05))
  }

  "A CV that is no PV" should "be drawn from the PVs it combines, true and transmitted, beside its limit (AIACE F_0072)" in {
    val dP  = CvDescriptor("dP", "bar", ValueRange(0, 4), CvKind.UpperLimit, Map("PT1" -> 1.0, "FT2" -> -1.0))
    val r   = runState().copy(cvs = cvs :+ dP)
    val win = window.map(c => c.copy(sp = Values(c.sp.byName + ("dP" -> 1.8))))
    val ts  = Chart.traces(r, win, ChartView.SmallMultiples)
    def near(t: Option[Trace], v: Double) = t.exists(x => x.y.nonEmpty && x.y.forall(y => math.abs(y - v) < 1e-12))
    assert(near(ts.find(_.name == "dP"), 1.0 - 0.5), ts.map(_.name))
    assert(near(ts.find(_.name == "dP transmitted"), 1.0 - 0.52))
    assert(ts.find(_.name == "dP").map(_.axis) == ts.find(_.name == "dP setpoint").map(_.axis))
    assert(ts.find(_.name == "dP").map(_.axis) != ts.find(_.name == "PT1").map(_.axis))
    assert(ts.count(_.name == "FT2") == 1, "a CV that is a PV is drawn once, as the PV")
  }

  "The figure" should "be one trace per line, the overlay on a 0-100 % axis" in {
    val f = Chart.figure(PageState.empty.withRun(runState()).fold(message(window)))
    assert(f.map(_.traces.size).contains(Chart.traces(runState(), window, ChartView.Overlay).size))
    assert(f.exists(_.layout("yaxis")("title")("text").str == "% of range"))
    assert(Chart.figure(PageState.empty).isEmpty)
  }

  "Plotly's trace" should "be SVG lines from JS arrays, hovering numbers, not a string per point (AIACE F_0073)" in {
    val ts = Chart.traces(runState(), window, ChartView.Overlay)
    val t  = ts.find(_.name == "FT2").getOrElse(fail("no FT2"))
    val o  = Chart.plotly(t, ChartView.Overlay).asInstanceOf[js.Dynamic]
    assert(o.selectDynamic("type").asInstanceOf[String] == "scatter")
    assert(js.isUndefined(o.selectDynamic("text")))
    assert(o.selectDynamic("y").asInstanceOf[js.Array[Double]].toVector == t.y)
    assert(o.selectDynamic("customdata").asInstanceOf[js.Array[Double]].toVector == Vector(0.5, 0.5))
    assert(o.selectDynamic("hovertemplate").asInstanceOf[String] == Chart.hoverTemplate(t, ChartView.Overlay))
    val small = Chart.traces(runState(), window, ChartView.SmallMultiples).find(_.name == "FT2").getOrElse(fail("no FT2"))
    assert(js.isUndefined(Chart.plotly(small, ChartView.SmallMultiples).asInstanceOf[js.Dynamic].selectDynamic("customdata")))
  }

  "A redraw" should "be due only when the window, the run or the view changed (AIACE F_0073)" in {
    val s0 = PageState.empty.withRun(runState()).fold(message(window))
    assert(!Chart.changed(s0, s0))
    assert(!Chart.changed(s0, s0.copy(error = Some(Notice(Area.Run, "refused")))), "a notice draws nothing")
    assert(!Chart.changed(s0, s0.copy(run = s0.run.map(_.copy()))), "a state fetched again, equal")
    assert(Chart.changed(s0, s0.fold(message(Vector(cycle(2))))))
    assert(Chart.changed(s0, s0.copy(view = ChartView.SmallMultiples)))
    val other = s0.run.map(r => r.copy(station = if r.station == Station.Manual then Station.Auto else Station.Manual))
    assert(Chart.changed(s0, s0.copy(run = other)), "another station: the proposed MVs come or go")
  }

  "A number" should "render the same on every platform, at four significant digits" in {
    assert(Chart.render(0.5) == "0.5000" && Chart.render(68.199) == "68.20" && Chart.render(1234.5) == "1235")
    assert(Chart.render(0.0) == "0" && Chart.render(-0.0625) == "-0.06250")
  }
