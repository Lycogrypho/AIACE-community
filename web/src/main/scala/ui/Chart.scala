package it.grypho.scala.aiace
package ui

import contract.*
import protocol.*

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** One line of the chart.
 *
 *  @param name    its legend entry
 *  @param x       plant times, in seconds
 *  @param y       values: % of range in the overlay, engineering units in small multiples
 *  @param hover   the values in engineering units, which the hover shows (`NaN` where there is none)
 *  @param unit    their unit
 *  @param dash    Plotly's dash style
 *  @param opacity 1 for true values, less for transmitted ones
 *  @param axis    the y axis, from 1
 *  @param color   its colour, if not Plotly's next one: the same variable of two compared runs shares one (AIACE F_0034)
 */
final case class Trace(name: String, x: Vector[Double], y: Vector[Double], hover: Vector[Double], unit: String,
                       dash: String, opacity: Double, axis: Int, color: Option[String] = None)

/** The chart of a page state.
 *
 *  @param traces its lines
 *  @param layout Plotly's layout, as JSON
 *  @param view   overlay or small multiples
 */
final case class Figure(traces: Vector[Trace], layout: ujson.Obj, view: ChartView)

/** The chart as data (AIACE Q6, AIACE Q24, AIACE Q26): traces built from the run's descriptors and its window of cycles, and
 *  Plotly's figure from them. Pure, so the browser only hands the figure to `Plotly.react`.
 */
object Chart:

  /** `v` in % of `r`: the scale every variable shares in the overlay (AIACE Q26), the one the noise uses (AIACE Q4). */
  def percent(v: Double, r: ValueRange): Double = 100 * (v - r.lo) / r.span

  /** A number at four significant digits, built from `%f` so it reads the same on the JVM and in the
   *  browser (METHODOLOGY 12.4: a `Double`'s own rendering differs on Scala.js). */
  def render(v: Double): String =
    if v == 0 || !v.isFinite then if v == 0 then "0" else v.toString
    else
      val decimals = math.max(0, 3 - math.floor(math.log10(math.abs(v))).toInt)
      s"%.${decimals}f".format(v)

  private final case class Series(name: String, unit: String, range: ValueRange, values: Vector[Option[Double]],
                                  dash: String, opacity: Double, axisOf: String)

  /** The traces of a window: per MV its position, the commanded value and, while the MV is the operator's - in Manual,
   *  or in manual in Auto (AIACE F_0032) - the controller's proposal (dotted, AIACE Q24); per PV its true value and its transmitted one (faint); per CV that is no PV (dP =
   *  PT1 - PT2) its value from the PVs it combines, true and transmitted, beside its limit (AIACE F_0072: the controller
   *  reads it, the chart showed only its limit); per CV with a setpoint, the setpoint (dashed).
   *
   *  @param run    the run's descriptors and station
   *  @param window the cycles to draw
   *  @param view   overlay or small multiples
   */
  def traces(run: RunState, window: Vector[CycleSample], view: ChartView): Vector[Trace] =
    def col(f: CycleSample => Values, n: String) = window.map(c => f(c).get(n))
    val mv = run.mvs.flatMap { d =>
      Vector(Series(d.name, d.unit, d.range, col(_.applied, d.name), "solid", 1, d.name),
             Series(s"${d.name} commanded", d.unit, d.range, col(_.commanded, d.name), "dashdot", 0.6, d.name)) ++
        Option.when(run.operates(d.name) && window.exists(_.proposed.get(d.name).isDefined))(
          Series(s"${d.name} proposed", d.unit, d.range, col(_.proposed, d.name), "dot", 0.8, d.name)).toVector
    }
    val pv = run.pvs.flatMap { d =>
      Vector(Series(d.name, d.unit, d.range, col(_.pv, d.name), "solid", 1, d.name),
             Series(s"${d.name} transmitted", d.unit, d.range, col(_.transmitted, d.name), "solid", 0.35, d.name))
    }
    val combined = run.cvs.filterNot(cv => run.pvs.exists(_.name == cv.name)).flatMap { cv =>
      Vector(Series(cv.name, cv.unit, cv.range, window.map(c => cv.value(c.pv)), "solid", 1, s"cv:${cv.name}"),
             Series(s"${cv.name} transmitted", cv.unit, cv.range, window.map(c => cv.value(c.transmitted)), "solid", 0.35,
                    s"cv:${cv.name}"))
    }
    // One line per reference: a band's two limits are two (AIACE F_0162).
    val sp = run.cvs.flatMap { cv =>
      cv.references.filter(r => window.exists(_.sp.get(r).isDefined)).map { r =>
        Series(if cv.kind == CvKind.Within then r else s"$r setpoint", cv.unit, cv.range, col(_.sp, r), "dash", 0.9,
               if run.pvs.exists(_.name == cv.name) then cv.name else s"cv:${cv.name}")
      }
    }
    val all  = mv ++ pv ++ combined ++ sp
    val axes = all.map(_.axisOf).distinct
    val x    = window.map(_.time)
    all.map { s =>
      val real = s.values.map(_.getOrElse(Double.NaN))
      val y    = if view == ChartView.Overlay then real.map(percent(_, s.range)) else real
      Trace(s.name, x, y, real, s.unit, s.dash, s.opacity, if view == ChartView.Overlay then 1 else axes.indexOf(s.axisOf) + 1)
    }

  private def axisName(k: Int) = if k == 1 then "y" else s"y$k"

  /** A trace's hover: its variable, the value in engineering units at four significant digits, the unit. Plotly
   *  formats it from numbers - in the overlay from `customdata`, since `y` is in % of range there - so no string is
   *  built per point (AIACE F_0073: about 60 000 a second at 10 Hz).
   *
   *  @param t    the trace
   *  @param view overlay or small multiples
   */
  def hoverTemplate(t: Trace, view: ChartView): String =
    val value = if view == ChartView.Overlay then "%{customdata:.4g}" else "%{y:.4g}"
    s"${t.name.takeWhile(_ != ' ')} $value ${t.unit}".trim + "<extra></extra>"

  /** Plotly's trace object, from JS arrays: no JSON text in between (AIACE F_0073). SVG `scatter`, not WebGL's
   *  `scattergl`: a few hundred points a line need no WebGL, whose buffers live outside the JS heap. A `NaN` is a gap.
   *
   *  @param t    the trace
   *  @param view overlay or small multiples
   */
  def plotly(t: Trace, view: ChartView): js.Object =
    val trace = js.Dynamic.literal(`type` = "scatter", mode = "lines", name = t.name, x = t.x.toJSArray,
                                   y = t.y.toJSArray, hovertemplate = hoverTemplate(t, view), opacity = t.opacity,
                                   line = js.Dynamic.literal(dash = t.dash, width = 1.5), yaxis = axisName(t.axis))
    t.color.foreach(c => trace.line.updateDynamic("color")(c))
    if view == ChartView.Overlay then trace.updateDynamic("customdata")(t.hover.toJSArray)
    trace

  /** Whether `after` draws differently from `before`: another window of cycles, run state or view. The window is
   *  compared by reference - only a stream message makes a new one - not point by point (AIACE F_0073).
   *
   *  @param before the state drawn last
   *  @param after  the state now
   */
  def changed(before: PageState, after: PageState): Boolean =
    !(before.window eq after.window) || before.view != after.view || before.run != after.run

  /** The chart of a page state, or nothing before the first state.
   *
   *  @param state the page
   */
  def figure(state: PageState): Option[Figure] =
    state.run.map { run =>
      val ts = traces(run, state.window, state.view)
      val layout = ujson.Obj("margin" -> ujson.Obj("l" -> 60, "r" -> 20, "t" -> 20, "b" -> 40),
                             "showlegend" -> true, "hovermode" -> "closest", "uirevision" -> "keep",
                             "xaxis" -> ujson.Obj("title" -> ujson.Obj("text" -> "plant time (s)")))
      state.view match
        case ChartView.Overlay =>
          layout("yaxis") = ujson.Obj("title" -> ujson.Obj("text" -> "% of range"), "range" -> ujson.Arr(-5, 105))
        case ChartView.SmallMultiples =>
          val n = math.max(1, ts.map(_.axis).maxOption.getOrElse(1))
          // The x axis anchors to the first y axis by default, which here is the top row: it would be drawn across
          // the second plot (AIACE F_0050). The last axis is the bottom row.
          layout("xaxis")("anchor") = axisName(n)
          (1 to n).foreach { k =>
            val top = 1.0 - (k - 1).toDouble / n
            val title = ts.find(_.axis == k).map(t => s"${t.name.takeWhile(_ != ' ')}").getOrElse("")
            layout(if k == 1 then "yaxis" else s"yaxis$k") =
              ujson.Obj("domain" -> ujson.Arr(top - 1.0 / n + 0.02, top), "title" -> ujson.Obj("text" -> title))
          }
      Figure(ts, layout, state.view)
    }
