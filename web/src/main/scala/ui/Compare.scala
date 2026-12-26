package it.grypho.scala.aiace
package ui

import protocol.*

import scala.scalajs.js

/** The Compare drawer as data (AIACE F_0034): what it offers, what it asks the server, and the figure of two recorded
 *  runs. Pure, so it is tested on Node; [[Page]] only fetches and hands the figure to Plotly.
 */
object Compare:

  /** The colours of a comparison, one per variable and the same in both runs: Plotly's own first ten. */
  val Palette: Vector[String] =
    Vector("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf")

  /** The columns the drawer offers: the run's MVs, its PVs and a setpoint per CV that has one, named as the CSV
   *  and the series name them (`<cv>_sp`).
   *
   *  @param run the run in force
   */
  def columns(run: RunState): Vector[String] =
    run.mvs.map(_.name) ++ run.pvs.map(_.name) ++ run.sp.byName.keys.toVector.sorted.map(n => s"${n}_sp")

  /** A recorded run as the chooser names it: id, start, controller, cycles and scenario.
   *
   *  @param r the run
   */
  def label(r: RecordedRun): String =
    (Vector(s"#${r.id}", r.startedAt.take(19).replace('T', ' '), r.controller.getOrElse("no controller"),
            s"${r.cycles} cycles") ++ r.scenario).mkString(" - ")

  /** The request of chosen columns of a run: each name URL-encoded, a comma between them.
   *
   *  @param run     the run's database id
   *  @param columns the columns
   */
  def seriesUrl(run: Long, columns: Vector[String]): String =
    s"/api/runs/$run/series?names=${columns.map(js.URIUtils.encodeURIComponent).mkString(",")}"

  /** Two runs on one axis, in % of range against the cycle counted from each run's start, the second dashed; a
   *  variable keeps its colour in both, the hover shows its value in its unit.
   *
   *  @param first  the first run's series
   *  @param second the second run's series
   */
  def figure(first: RunSeries, second: RunSeries): Figure =
    val names = (first.columns ++ second.columns).map(_.column).distinct
    def traces(s: RunSeries, dash: String) = s.columns.map { c =>
      val real = c.values.map(_.getOrElse(Double.NaN))
      Trace(s"${c.column} #${s.run}", s.cycles.map(_.toDouble), real.map(Chart.percent(_, c.range)), real, c.unit,
            dash, 1, 1, Some(Palette(names.indexOf(c.column) % Palette.size)))
    }
    val layout = ujson.Obj("margin" -> ujson.Obj("l" -> 60, "r" -> 20, "t" -> 20, "b" -> 40),
                           "showlegend" -> true, "hovermode" -> "closest",
                           "xaxis" -> ujson.Obj("title" -> ujson.Obj("text" -> "cycle from the run's start")),
                           "yaxis" -> ujson.Obj("title" -> ujson.Obj("text" -> "% of range"), "range" -> ujson.Arr(-5, 105)))
    Figure(traces(first, "solid") ++ traces(second, "dash"), layout, ChartView.Overlay)
