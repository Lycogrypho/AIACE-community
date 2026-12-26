package it.grypho.scala.aiace
package controller
package identify

import contract.*
import it.grypho.scala.leonardo.control.{ArxCriterion, ArxMimoModel, arxOrderSelection, arxPredictionError, arxSimulationError}
import it.grypho.scala.leonardo.core.{Environment, Limit, _MatrixValue}

import scala.annotation.tailrec
import it.grypho.scala.leonardo.probability.prbsSequence

/** Learn's settings, from the parameters (AIACE Q17).
 *
 *  @param amplitude  the excitation, % of each MV's range either side of the learning point
 *  @param bit        cycles each PRBS bit is held: shorter bits than the actuators' ramps are invisible
 *  @param cycles     how many cycles are recorded
 *  @param hysteresis how far below a learning limit, as a fraction of the CV's range, excitation resumes
 */
final case class LearnSettings(amplitude: Double, bit: Int, cycles: Int, hysteresis: Double)

/** Learn's parameters, as every kind lists them (AIACE F_0143). */
object LearnSettings:
  import Common.*

  /** Learn's parameters, in the schema's order.
   *
   *  @param amplitude the excitation's description, worded for the kind's experiments
   */
  def specs(amplitude: String): Vector[ParameterSpec] = Vector(
    real("learn_amplitude", "%", 0.5, 50, 10, amplitude),
    integer("learn_bit", "cycles", 1, 100, 4, "Learn: cycles per PRBS bit"),
    integer("learn_cycles", "cycles", Identification.MinCycles, 100000, 600, "Learn: cycles recorded"),
    real("learn_hysteresis", "", 0, 0.5, 0.025, "Learn: fraction of range below a learning limit to resume"))

  /** Learn's settings from a validated set of values.
   *
   *  @param v the values
   */
  def from(v: ParameterValues): LearnSettings =
    LearnSettings(v.number("learn_amplitude"), v.count("learn_bit"), v.count("learn_cycles"), v.number("learn_hysteresis"))

/** Time-shared Hybrid's settings, from the parameters (AIACE Q44, AIACE F_0116): both kinds' windows of control and re-learning.
 *
 *  @param window    cycles of control between checks
 *  @param threshold the one-step error, fraction of range, above which a model of unknown quality is re-learnt
 *  @param amplitude the re-learning excitation, % of range around the current MVs
 *  @param cycles    cycles of re-learning
 *  @param ratio     the multiple of a known model's validation error that triggers re-learning (AIACE F_0047)
 *  @param floor     the least threshold for a known model, fraction of range (AIACE F_0086)
 */
final case class RelearnSettings(window: Int, threshold: Double, amplitude: Double, cycles: Int, ratio: Double, floor: Double)

/** Time-shared Hybrid's parameters, as every kind lists them (AIACE F_0143). */
object RelearnSettings:
  import Common.*

  /** Time-shared Hybrid's parameters, in the schema's order.
   *
   *  @param floor  the floor's description
   *  @param cycles the re-learning cycles' description, worded for the kind's experiments
   */
  def specs(floor: String, cycles: String): Vector[ParameterSpec] = Vector(
    integer("hybrid_window", "cycles", 30, 100000, 300, "Hybrid: control cycles between checks"),
    real("hybrid_ratio", "", 1.0, 100, 1.1, "Hybrid: re-learn when the one-step error passes this multiple of the model's validation error"),
    real("hybrid_floor", "", 0, 1, 0.003, floor),
    real("hybrid_threshold", "", 1e-6, 1, 0.05, "Hybrid: absolute threshold, for a model of unknown quality"),
    real("hybrid_amplitude", "%", 0.5, 50, 5, "Hybrid: re-learning excitation, % of range around the current MVs"),
    integer("hybrid_cycles", "cycles", Identification.MinCycles, 100000, 120, cycles))

  /** Time-shared Hybrid's settings from a validated set of values.
   *
   *  @param v the values
   */
  def from(v: ParameterValues): RelearnSettings =
    RelearnSettings(v.count("hybrid_window"), v.number("hybrid_threshold"), v.number("hybrid_amplitude"), v.count("hybrid_cycles"),
                    v.number("hybrid_ratio"), v.number("hybrid_floor"))

/** One cycle as identification reads it (AIACE F_0059: a pair of vectors had no names).
 *
 *  @param u  the MVs applied in the cycle
 *  @param y  the CVs measured at its start
 *  @param pv the PVs the CVs combine, measured with them, in the configuration's order - the data a structural
 *            hypothesis is fitted on
 *            (AIACE F_0033); empty where none were given (autotuning's loop runs on the CVs alone)
 */
final case class Record(u: Vector[Double], y: Vector[Double], pv: Vector[Double] = Vector.empty)

/** Where Learn is (AIACE Q42); its label is the status phase the page shows.
 *
 *  @param label the status phase
 */
enum LearnPhase(val label: String):
  /** In Auto, ramping to the learning point. */
  case Approaching extends LearnPhase("approaching")
  /** Exciting the process with the PRBS. */
  case Exciting extends LearnPhase("exciting")
  /** In Manual, recording the operator's moves. */
  case Recording extends LearnPhase("recording")
  /** The records are taken; the identification runs off the cycle (AIACE F_0161) while the learning point is held. */
  case Identifying extends LearnPhase("identifying")
  /** A model was identified. */
  case Ready extends LearnPhase("ready")
  /** Identification refused; the message says why. */
  case Refusing extends LearnPhase("refusing")

/** Learn in progress (AIACE DesignNotes Q42).
 *
 *  @param phase    where it is
 *  @param k        excitation cycles run
 *  @param paused   whether a learning limit has stopped the excitation
 *  @param bits     one PRBS per MV, +-1
 *  @param records  the cycles recorded, oldest first
 *  @param message  why identification refused, if it did
 */
final case class Learning(phase: LearnPhase, k: Int, paused: Boolean, bits: Vector[Vector[Double]], records: Vector[Record],
                          message: String)

/** An identified model: Leonardo's MIMO ARX, CVs from MVs, with the input delay its realisation needs - the model
 *  every kind learns.
 *
 *  @param arx the model's blocks
 *  @param nk  the input delay, at least 1 (the NMSS realisation refuses 0)
 */
final case class ArxModel(arx: ArxMimoModel, nk: Int):
  /** The output order. */
  def na: Int = arx.a.size
  /** The input order. */
  def nb: Int = arx.b.size

  /** Why the model cannot serve `p` CVs from `m` MVs, if it cannot: a model of other dimensions makes the
   *  prediction throw (AIACE F_0051), so it is refused before.
   *
   *  @param p the controller's CVs
   *  @param m its MVs
   *  @return why it does not fit, or none
   */
  def misfit(p: Int, m: Int): Option[String] =
    import ArxModel.{MaxDelay, MaxOrder}
    val fits = arx.a.forall(a => a.rows == p && a.cols == p) && arx.b.forall(b => b.rows == p && b.cols == m)
    // An imported model is untrusted: a delay of 5000 built 15 000-state matrices on the first cycle (AIACE F_0131).
    if nk < 1 || nk > MaxDelay then Some(s"the model's delay nk = $nk: Learn identifies 1 to $MaxDelay")
    else if na > MaxOrder || nb < 1 || nb > MaxOrder then
      Some(s"the model's orders na = $na, nb = $nb: Learn identifies na up to $MaxOrder and nb from 1 to $MaxOrder")
    else Option.when(!fits) {
      val outs = (arx.a ++ arx.b).map(_.rows).distinct.mkString("/")
      val ins  = arx.b.map(_.cols).distinct.mkString("/")
      s"the model has $outs outputs and $ins inputs, the controller $p CVs and $m MVs"
    }

/** The bounds of the models identification makes, which a model read from a document must keep (AIACE F_0131). */
object ArxModel:
  /** The largest output and input order identification selects. */
  val MaxOrder: Int = 3
  /** The largest delay, in cycles, identification selects. */
  val MaxDelay: Int = 2

/** The excitation Learn and Hybrid's re-learning apply (AIACE Q17): one PRBS per MV around a point. */
object Excitation:

  /** One PRBS per MV, long enough for `settings.cycles`: distinct seeds so the MVs' sequences are uncorrelated (AIACE Q17);
   *  fixed seeds, as a controller is not told the run's - a Learn run is then repeatable by itself.
   *
   *  @param mvs      how many MVs
   *  @param settings Learn's settings
   *  @return the sequences, +-1
   */
  def bits(mvs: Int, settings: LearnSettings): Vector[Vector[Double]] =
    val n = settings.cycles / math.max(1, settings.bit) + 2
    (0 until mvs).toVector.map(i => prbsSequence(9, n, 1009L + 97L * i).getOrElse(Vector.fill(n)(1.0)))

  /** A value kept inside an MV's Learn band ([[contract.VariableDescriptor.learnable]], AIACE F_0164).
   *
   *  @param d the MV
   *  @param v the value
   */
  def inBand(d: VariableDescriptor, v: Double): Double = math.max(d.learnable.lo, math.min(d.learnable.hi, v))

  /** Where Learn excites around: each MV's configured learning point, else where it is now, inside its Learn band.
   *
   *  @param mvs   the MVs
   *  @param point the configured learning point, by MV
   *  @param now   the MVs applied
   */
  def point(mvs: Vector[VariableDescriptor], point: Map[String, Double], now: Vector[Double]): Vector[Double] =
    mvs.zip(now).map((d, u) => inBand(d, point.getOrElse(d.name, u)))

  /** The excitation at cycle `k`: `point` plus a PRBS of `amplitude` % of each MV's range, each bit held `bit` cycles,
   *  inside each MV's Learn band (AIACE F_0164).
   *
   *  @param mvs       the MVs, for their ranges and Learn bands
   *  @param point     where it excites around
   *  @param amplitude % of each MV's range
   *  @param bits      the sequences, from [[bits]]
   *  @param k         the excitation cycle
   *  @param bit       cycles per bit
   *  @return the MVs to apply
   */
  def at(mvs: Vector[VariableDescriptor], point: Vector[Double], amplitude: Double, bits: Vector[Vector[Double]], k: Int,
         bit: Int): Vector[Double] =
    val step = k / math.max(1, bit)
    mvs.indices.toVector.map(i => inBand(mvs(i), point(i) + amplitude / 100 * mvs(i).range.span * bits(i)(step % bits(i).size)))

/** The learning limits (AIACE O31, AIACE Q42): excitation pauses at a limit CV's learning limit and resumes below it. */
object LearningGuard:

  /** Whether the CVs pass a learning limit (`over`), or have come back under it by the hysteresis (`clear`).
   *
   *  @param cvs        the CVs
   *  @param limits     each limit CV's learning limit, by its reference: a `within` CV's two (AIACE F_0162)
   *  @param y          the CVs now
   *  @param hysteresis how far back, fraction of the CV's range, clears the limit
   *  @return over, clear
   */
  def check(cvs: Vector[CvDescriptor], limits: Map[String, Double], y: Vector[Double], hysteresis: Double): (Boolean, Boolean) =
    // A CV is guarded on the sides it has a learning limit on, as its kind reads them (CvDescriptor.bounds).
    val active = cvs.zip(y).filter((cv, _) => cv.references.exists(limits.contains))
    val over   = active.exists((cv, v) => cv.excess(v, limits.get(_)) > 0)
    val clear  = active.forall { (cv, v) =>
      val margin   = hysteresis * cv.range.span
      val (lo, hi) = cv.bounds(limits.get(_))
      v > lo + margin && v < hi - margin
    }
    (over, clear)

/** Identification from recorded cycles, and the errors a model is judged by (AIACE Q17, AIACE Q41, AIACE Q44). */
object Identification:

  /** The fewest cycles a Learn or a re-learning may record (AIACE F_0133): their records align into as many rows, split 70 / 30,
   *  and the split needs 20 estimation and 10 validation rows - 31 rows leave 21 and 10, the schemas' former 30 left 9. */
  val MinCycles: Int = 31

  /** The orders [[identify]] selects among, na and nb. */
  private val Orders = 1 to ArxModel.MaxOrder
  /** The delays [[identify]] selects among. */
  private val Delays = 1 to ArxModel.MaxDelay
  private val Grid   = for na <- Orders; nb <- Orders; nk <- Delays yield (na, nb, nk)

  /** The estimation part of `n` aligned rows: the first 70 %. */
  private def estimation(n: Int): Int = (n * 0.7).toInt

  /** The work Leonardo's order selection counts for `records` records of `p` CVs and `m` MVs, split as [[identify]]
   *  splits them (F_0018): every candidate's regressor matrix, `r` rows by `c = p·na + m·nb` columns, costs
   *  `max(r, c)·min(r, c)²`, summed over the grid; `r` is the estimation rows less the grid's longest lag.
   *
   *  @param records the records
   *  @param p       the CVs
   *  @param m       the MVs
   *  @return the work, which `arxOrderSelection` holds to `Limit.MaxArxOrderWork` before any fit
   */
  def selectionWork(records: Int, p: Int, m: Int): Long =
    val lag  = Grid.map((na, nb, nk) => math.max(na, nk + nb - 1)).max
    val rows = math.max(0L, estimation(math.max(0, records - 1)).toLong - lag)
    Grid.map { (na, nb, _) =>
      val cols = p.toLong * na + m.toLong * nb
      math.max(rows, cols) * math.min(rows, cols) * math.min(rows, cols)
    }.sum

  /** The most records [[identify]] takes for `p` CVs and `m` MVs (F_0018): one more, and Leonardo's order selection
   *  refuses them as too large - known before Learn records a cycle. The cap is read from Leonardo's defaults, so the
   *  two cannot disagree.
   *
   *  @param p the CVs
   *  @param m the MVs
   *  @return the largest record count within `Limit.MaxArxOrderWork`
   */
  def maxRecords(p: Int, m: Int): Int =
    val cap = Environment().limits(Limit.MaxArxOrderWork)
    // The work never falls as the records grow: bisected, `lo` within the cap, `hi` past it.
    @tailrec def search(lo: Int, hi: Int): Int =
      if hi - lo <= 1 then lo
      else
        val mid = lo + (hi - lo) / 2
        if selectionWork(mid, p, m) <= cap then search(mid, hi) else search(lo, mid)
    search(0, Int.MaxValue)

  private def matrix(rows: Vector[Vector[Double]]): _MatrixValue =
    val (dim, n) = (rows.headOption.fold(0)(_.size), rows.size)
    _MatrixValue(dim, n, Array.tabulate(dim * n)(idx => rows(idx % n)(idx / n)))

  private def centred(rows: Vector[Vector[Double]]): Vector[Vector[Double]] =
    val mean = rows.transpose.map(c => c.sum / c.size)
    rows.map(_.zip(mean).map(_ - _))

  /** A model from recorded cycles, with its quality, or why none.
   *
   *  Aligned as AIACE F_0026 found: `u[k]` is the MV applied in cycle k, `y[k]` the CVs measured before it, so the
   *  model's delay is at least 1, as its realisation needs; both centred on their means, since on absolute values
   *  the inputs are nearly constant columns and the regression is refused as unexcited (AIACE Q41). Orders by BIC over
   *  na 1..3, nb 1..3, nk 1..2 on the first 70 %, scored and validated on the last 30 % (AIACE Q17).
   *
   *  @param records the cycles, oldest first
   *  @param cvs     the CVs, for their ranges
   *  @return the model and its quality - the one-step RMS error on the validation data, the worst CV's, as a
   *          fraction of its range - or why there is none
   */
  def identify(records: Vector[Record], cvs: Vector[CvDescriptor]): Either[String, (ArxModel, Double)] =
    split(records).flatMap { (ue, ye, uv, yv) =>
      val env = Environment()
      for
        sel   <- arxOrderSelection(ue, ye, Orders, Orders, Delays, ArxCriterion.BIC, Some((uv, yv)), env).left.map(_.toString)
        error <- relative(ArxModel(sel.model, sel.nk), uv, yv, cvs)
      yield (ArxModel(sel.model, sel.nk), error)
    }

  /** The aligned, centred records split 70 / 30 into estimation and validation matrices. */
  private def split(records: Vector[Record]) =
    val (u, y) = aligned(records)
    val cut = estimation(u.size)
    Either.cond(cut >= 20 && u.size - cut >= 10, (matrix(u.take(cut)), matrix(y.take(cut)), matrix(u.drop(cut)), matrix(y.drop(cut))),
                s"too few cycles recorded: ${records.size}")

  private def aligned(records: Vector[Record]) =
    (centred(records.drop(1).map(_.u)), centred(records.dropRight(1).map(_.y)))

  private def relative(m: ArxModel, u: _MatrixValue, y: _MatrixValue, cvs: Vector[CvDescriptor]): Either[String, Double] =
    arxPredictionError(m.arx, m.nk, u, y, Environment()).left.map(_.toString).map(e => worst(e.rms, cvs))

  /** The worst CV's RMS as a fraction of its range: every error a model is judged by here (AIACE F_0104). */
  private def worst(rms: IterableOnce[Double], cvs: Vector[CvDescriptor]): Double =
    cvs.zip(rms).map((cv, r) => r / cv.range.span).maxOption.getOrElse(1.0)

  /** A model's error on the validation part of some records, exactly as [[identify]] scores a candidate - so an
   *  old model and a new one are compared on the same data (Hybrid, AIACE Q44).
   *
   *  @param m       the model
   *  @param records the cycles, oldest first
   *  @param cvs     the CVs, for their ranges
   *  @return the error, fraction of range, or why none
   */
  def validationError(m: ArxModel, records: Vector[Record], cvs: Vector[CvDescriptor]): Either[String, Double] =
    split(records).flatMap((_, _, uv, yv) => relative(m, uv, yv, cvs))

  /** A model's one-step error over a whole window of records (Hybrid's check, AIACE Q17): the worst CV's RMS as a
   *  fraction of its range.
   *
   *  @param m       the model
   *  @param records the window, oldest first
   *  @param cvs     the CVs, for their ranges
   *  @return the error, or why none
   */
  def oneStepError(m: ArxModel, records: Vector[Record], cvs: Vector[CvDescriptor]): Either[String, Double] =
    val (u, y) = aligned(records)
    if u.size < 10 then Left(s"too few cycles: ${records.size}") else relative(m, matrix(u), matrix(y), cvs)

  /** A model's free-run error over a whole window of records (AIACE F_0084): its own outputs fed back, the recorded
   *  inputs driving it - the worst CV's RMS as a fraction of its range. The test of a model used over a horizon: on
   *  slow valves a model with the wrong gain still predicts one step from the step before.
   *
   *  @param m       the model
   *  @param records the window, oldest first
   *  @param cvs     the CVs, for their ranges
   *  @return the error, or why none
   */
  def freeRunError(m: ArxModel, records: Vector[Record], cvs: Vector[CvDescriptor]): Either[String, Double] =
    val (u, y) = aligned(records)
    if u.size < 10 then Left(s"too few cycles: ${records.size}")
    else arxSimulationError(m.arx, m.nk, matrix(u), matrix(y), Environment()).left.map(_.toString).map(e => worst(e.rms, cvs))

/** Where time-shared Hybrid is; its label is the status phase the page shows.
 *
 *  @param label the status phase
 */
enum HybridPhase(val label: String):
  /** Controlling, the window filling. */
  case Controlling extends HybridPhase("controlling")
  /** Re-learning around the held MVs. */
  case Relearning extends HybridPhase("relearning")

/** Time-shared Hybrid (AIACE O18, AIACE Q17, AIACE Q44): control windows, a check of the model's one-step error on each, and a
 *  short re-learning window when it is too large.
 *
 *  @param phase   where it is
 *  @param window  the control window's records, oldest first
 *  @param base    the MVs the re-learning excites around: those the controller held when it began
 *  @param k       re-learning cycles run
 *  @param paused  whether a learning limit stopped the excitation
 *  @param bits    one PRBS per MV
 *  @param records the re-learning window's records
 */
final case class HybridState(phase: HybridPhase, window: Vector[Record], base: Vector[Double], k: Int, paused: Boolean,
                             bits: Vector[Vector[Double]], records: Vector[Record])

/** Hybrid's rules, whatever the kind (AIACE Q17, AIACE Q44). */
object Relearn:

  /** Whether a new model replaces the old: only when it predicts the same validation data better (AIACE Q17 - a refusal
   *  to update beats a confidently wrong model).
   *
   *  @param oldError the old model's validation error
   *  @param newError the candidate's
   *  @return whether to swap
   */
  def accept(oldError: Double, newError: Double): Boolean = newError < oldError

  /** The one-step error above which Hybrid re-learns (AIACE F_0047, AIACE F_0086): `ratio` times the model's
   *  own validation error when Learn measured it - the measurement noise is then part of the reference, so the
   *  threshold holds at any noise level - but never below `floor`, since without noise nothing else sets the
   *  reference and a window crossed it at 0.12 % of range (measured); or the absolute `absolute` for a model of
   *  unknown quality.
   *
   *  @param quality  the model's validation error at identification, as a fraction of range
   *  @param ratio    how many times that error a window may reach
   *  @param absolute the threshold without a known quality
   *  @param floor    the least threshold with a known quality, fraction of range
   *  @return the threshold, fraction of range
   */
  def threshold(quality: Option[Double], ratio: Double, absolute: Double, floor: Double): Double =
    quality.fold(absolute)(q => math.max(ratio * q, floor))

  /** A significant gain, against its row's largest, in range-scaled units: below it a sign is noise. */
  val Significant = 0.25
  /** The most a significant gain may grow or shrink from the anchor's. */
  val Stray = 1.5

  /** Why a candidate's steady-state gain is not plausible against an anchor's (AIACE F_0084, AIACE F_0125), or none. In a per-cycle
   *  (contemporary) Hybrid the estimate drifts in closed loop along the directions the moves hardly excite, a step at a
   *  time - each candidate judged only against the model before it, the gains drifted until signs flipped and the
   *  loop lost FT2 (measured on `valve-wear`); in the PID's Hybrid a short noisy re-identification predicted its own
   *  records better with gains the PID's laws, built on the gains alone, could not control (measured on `valve-wear`
   *  with noise). So a significant gain of the anchor - at least [[Significant]] of its row's largest, scaled by the
   *  ranges - must keep its sign and stay within a factor [[Stray]] (AIACE Q17: a refused update beats a confidently wrong
   *  model).
   *
   *  @param candidate the candidate's gain, CVs from MVs
   *  @param anchor    the anchor's
   *  @param cvs       the CVs, for their ranges
   *  @param mvs       the MVs, for theirs
   *  @return why the candidate is implausible, none when it is not
   */
  def implausible(candidate: _MatrixValue, anchor: _MatrixValue, cvs: Vector[CvDescriptor],
                  mvs: Vector[VariableDescriptor]): Option[String] =
    def scaled(g: _MatrixValue, i: Int, j: Int) = g(i, j) * mvs(j).range.span / cvs(i).range.span
    val strays = for
      i <- cvs.indices
      largest = mvs.indices.map(j => math.abs(scaled(anchor, i, j))).maxOption.getOrElse(0.0)
      j <- mvs.indices
      a = scaled(anchor, i, j)
      if math.abs(a) >= Significant * largest && largest > 0
      c = scaled(candidate, i, j)
      if c * a <= 0 || math.abs(c / a) > Stray || math.abs(c / a) < 1 / Stray
    yield s"${cvs(i).name} from ${mvs(j).name} ${Common.decimal("%.4g", candidate(i, j))} against the identified ${Common.decimal("%.4g", anchor(i, j))}"
    Option.when(strays.nonEmpty)(s"its steady-state gain strays from the identified model's: ${strays.mkString("; ")}")

  /** Hybrid at the start of a control window. */
  val controlling: HybridState =
    HybridState(HybridPhase.Controlling, Vector.empty, Vector.empty, 0, paused = false, Vector.empty, Vector.empty)
