package it.grypho.scala.aiace
package ui

import contract.*
import protocol.*

/** How the chart shows the run (AIACE O41): one overlaid plot in % of range, or one plot per variable. */
enum ChartView:
  /** Every trace on one 0-100 % axis: the default. */
  case Overlay
  /** One axis per variable, in its engineering unit. */
  case SmallMultiples

/** Where on the page a command came from, so its answer is shown there (AIACE F_0069: every answer went under the chart). */
enum Area:
  /** The top bar and the chart: running, resetting, scenarios, noise, recording, import. */
  case Run
  /** The plant panel: phases and the operator's MVs. */
  case Plant
  /** The controller panel: mode, station, Autotune, setpoints. */
  case Controller
  /** The Parameters drawer. */
  case Parameters
  /** The Compare drawer (AIACE F_0034). */
  case Compare

/** A refusal, with the area that asked.
 *
 *  @param area where the command came from
 *  @param text the reason
 */
final case class Notice(area: Area, text: String)

/** A CV as the controller panel shows it (AIACE F_0150).
 *
 *  @param value its value, if a cycle has run
 *  @param error setpoint minus value, or the margin to a limit (negative when passed); none without a setpoint
 *  @param limit whether the CV is a limit, its error then a margin
 */
final case class CvReading(value: Option[Double], error: Option[Double], limit: Boolean):
  /** Whether a limit is passed. */
  def violated: Boolean = limit && error.exists(_ < 0)

/** What the page shows: the last state served and the cycles streamed since (AIACE DesignNotes Q38). A pure value,
 *  so it is tested without a browser; the page only renders it.
 *
 *  @param run     the last `/api/state`, if one arrived
 *  @param window  the last [[PageState.Window]] cycles
 *  @param events  the last [[PageState.Events]] events, commands and cycles' own
 *  @param running whether the run is going
 *  @param skipped cycles the stream did not carry (the database has them)
 *  @param failure why the run stopped, if a step was refused
 *  @param error   the reason for the last refused command, with the area that sent it
 *  @param view    the chart's view
 *  @param offline whether the event stream has lost the server, which it retries (AIACE F_0145)
 *  @param epoch   the run the window belongs to, [[protocol.RunState.epoch]] (F_0020)
 */
final case class PageState(run: Option[RunState], window: Vector[CycleSample], events: Vector[Event], running: Boolean,
                           skipped: Long, failure: Option[String], error: Option[Notice], view: ChartView,
                           offline: Boolean = false, epoch: Long = 0L):

  /** Autotuning as its last event tells it: running, or how it ended (AIACE F_0069). */
  def autotuning: Option[String] =
    events.reverseIterator.find(_.kind.startsWith("autotune-")).map { e =>
      if e.is(EventKind.AutotuneStarted) then s"running - ${e.message}" else e.message
    }

  /** The scenario playing, as its start event tells it (AIACE F_0067); none once its end is told (AIACE F_0145). */
  def scenarioPlaying: Option[String] =
    events.reverseIterator.find(e => e.source == EventSource.Scenario && (e.is(EventKind.Scenario) || e.is(EventKind.ScenarioEnded)))
      .filter(_.is(EventKind.Scenario)).map(_.message)

  /** A CV as the operator reads it beside its setpoint (AIACE F_0150): its value from the latest transmitted PVs, and its
   *  error - setpoint minus value for a setpoint CV, the margin to the limit for a limit CV, negative when passed.
   *
   *  @param name the CV
   */
  def reading(name: String): CvReading =
    val cv    = run.flatMap(_.cvs.find(_.name == name))
    val last  = window.lastOption
    val value = for c <- cv; s <- last; v <- c.value(s.transmitted) yield v
    val error = for
      c <- cv
      v <- value
      s <- last
      e <- PageState.error(c, v, s.sp.get(_))
    yield e
    CvReading(value, error, cv.exists(_.kind != CvKind.Setpoint))

  /** Whether the controller has a model, as its latest status says; unknown before a cycle has run. */
  def modelReady: Option[Boolean] = window.lastOption.flatMap(_.status).map(_.ready)

  /** With a new state from the server. A new run - a later epoch: a Reset, an import, a restarted server - starts the
   *  window and the count of cycles not drawn again (F_0020: an import's cycle may lie anywhere in the window). A state of
   *  an earlier epoch, fetched before the run was replaced and answered after, changes nothing.
   *
   *  @param r the state
   */
  def withRun(r: RunState): PageState =
    if r.epoch < epoch then this
    else if r.epoch > epoch then copy(run = Some(r), running = r.running, window = Vector.empty, skipped = 0L, epoch = r.epoch)
    else copy(run = Some(r), running = r.running)

  /** With one stream message folded in: a later epoch's starts the window again, an earlier epoch's - still in the
   *  inbox when the run was replaced - is dropped whole (F_0020).
   *
   *  @param m the message
   */
  def fold(m: StreamMessage): PageState =
    if m.epoch < epoch then this
    else
      val (kept, before) = if m.epoch > epoch then (Vector.empty, 0L) else (window, skipped)
      copy(window = (kept ++ m.cycles).takeRight(PageState.Window),
           events = (events ++ m.events ++ m.cycles.flatMap(_.events)).takeRight(PageState.Events),
           running = m.running, skipped = before + m.skipped, failure = m.failure, epoch = m.epoch)

  /** The alarms raised at the latest cycle, by name. */
  def raisedAlarms: Vector[String] =
    window.lastOption.toVector.flatMap(_.alarms.collect { case (n, true) => n }).sorted

/** The page's starting point and bounds. */
object PageState:

  /** Cycles kept for the chart: AIACE Q24's scrolling window; the full history is in the database. */
  val Window = 600

  /** Events kept for the log. */
  val Events = 50

  /** A CV's error at a value: setpoint minus value, or the margin to its limit - to the nearer limit of a band
   *  (AIACE F_0162) - negative when passed; none while a reference it reads is missing.
   *
   *  @param cv    the CV
   *  @param value its value
   *  @param sp    the references by name
   */
  def error(cv: CvDescriptor, value: Double, sp: String => Option[Double]): Option[Double] =
    cv.kind match
      case CvKind.Setpoint   => sp(cv.name).map(_ - value)
      case CvKind.UpperLimit => sp(cv.name).map(_ - value)
      case CvKind.LowerLimit => sp(cv.name).map(value - _)
      case CvKind.Within     =>
        for
          lo <- sp(CvDescriptor.lowerOf(cv.name))
          hi <- sp(CvDescriptor.upperOf(cv.name))
        yield math.min(value - lo, hi - value)

  /** Nothing yet. */
  val empty: PageState = PageState(None, Vector.empty, Vector.empty, running = false, 0, None, None, ChartView.Overlay)
