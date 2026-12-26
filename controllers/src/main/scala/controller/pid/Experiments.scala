package it.grypho.scala.aiace
package controller
package pid

import contract.*
import identify.{Excitation, LearnPhase, LearningGuard, Record}
import it.grypho.scala.leonardo.control.{RelayState, relayAnalyze, relayStep}

/** How the PID learns (AIACE F_0111, AIACE F_0114), the `learn_method` parameter's choices; its label is the choice. */
enum LearnMethod(val label: String):
  /** `controller.identify`'s experiment: a PRBS per MV, then an ARX model (AIACE decision B1). */
  case Prbs extends LearnMethod("prbs")
  /** Step tests, one MV at a time, then an ARX model of their records. */
  case Steps extends LearnMethod("steps")
  /** A relay on each loop in turn (Astrom-Hagglund): an ultimate point per pair. */
  case Relay extends LearnMethod("relay")
  /** Ziegler and Nichols' closed-loop experiment on each loop in turn: an ultimate point per pair. */
  case Ziegler extends LearnMethod("zn-closed-loop")

/** One pair's ultimate point, from a relay or the closed-loop experiment (AIACE F_0114).
 *
 *  @param cv   the CV
 *  @param mv   the MV
 *  @param ku   the ultimate gain's magnitude, MV per CV
 *  @param pu   the ultimate period, seconds
 *  @param sign the process gain's sign, +1 or -1: the controller's gains take it
 */
final case class PairUltimate(cv: String, mv: String, ku: Double, pu: Double, sign: Double)

/** The settings of the experiments other than the PRBS, read from the parameters.
 *
 *  @param amplitude   the step's and the relay's amplitude, % of the MV's range
 *  @param hysteresis  the relay's half-band, and the least move read as an answer, fraction of the CV's range
 *  @param cycles      the most cycles a loop's relay or closed-loop experiment may run
 *  @param stepHold    the most cycles a step is held before the next, settled or not
 *  @param factor      the closed-loop experiment's gain factor at each raise
 *  @param hold        the closed-loop experiment's cycles at each gain
 *  @param ts          the sample time, seconds
 *  @param guard       the learning limits' hysteresis, fraction of range
 */
final case class ExperimentSettings(amplitude: Double, hysteresis: Double, cycles: Int, stepHold: Int, factor: Double,
                                    hold: Int, ts: Double, guard: Double)

/** An experiment in progress (AIACE F_0114).
 *
 *  @param method   which experiment
 *  @param stage    the step (steps) or the pair (relay, closed loop) under way
 *  @param k        cycles in the stage
 *  @param settling whether the stage still waits for the process at rest before it starts
 *  @param base     the MVs the stage starts from and the others are held at
 *  @param target   the CV's level the stage holds about (relay, closed loop)
 *  @param sign     the process gain's sign, once read (relay, closed loop); 0 before
 *  @param high     the relay's side
 *  @param gain     the closed-loop experiment's proportional gain
 *  @param since    the cycle of the stage the gain was last raised at
 *  @param ys       the CV's samples since the relay or the gain started
 *  @param records  the records (steps)
 *  @param found    the ultimate points found
 *  @param ended    once it has ended, how (ready or refusing) and the message
 *  @param us       the MV's applied samples beside `ys` (relay)
 */
final case class Experiment(method: LearnMethod, stage: Int, k: Int, settling: Boolean, base: Vector[Double],
                            target: Double, sign: Double, high: Boolean, gain: Double, since: Int, ys: Vector[Double],
                            records: Vector[Record], found: Vector[PairUltimate], ended: Option[(LearnPhase, String)] = None,
                            us: Vector[Double] = Vector.empty):
  /** The phase the status shows: approaching, exciting, or how it ended. */
  def phase: LearnPhase = ended.fold(if stage < 0 then LearnPhase.Approaching else LearnPhase.Exciting)(_._1)

/** What one cycle of an experiment decided. */
enum ExperimentOutcome:
  /** It goes on.
   *
   *  @param next     its next state
   *  @param proposal the MVs to propose
   *  @param message  the status message
   */
  case Going(next: Experiment, proposal: Vector[Double], message: String)
  /** The step tests are recorded: identify on them.
   *
   *  @param records the records, oldest first
   */
  case Recorded(records: Vector[Record])
  /** Every pair's ultimate point is found.
   *
   *  @param points the points
   */
  case Found(points: Vector[PairUltimate])
  /** The experiment cannot go on.
   *
   *  @param why the reason
   */
  case Refused(why: String)

/** The experiments other than the PRBS (AIACE F_0114): the step tests, the relay and the closed-loop experiment, each within
 *  the learning limits. */
object Experiments:

  /** Cycles at rest before a relay or a closed-loop experiment starts on a pair. */
  val Rest = 20
  /** Cycles a step is held at least, and quiet at its end, before the next. */
  val Quiet = 10

  /** An experiment at its start, approaching the learning point.
   *
   *  @param method the experiment
   *  @param point  the learning point
   *  @return the experiment, settling at the point
   */
  def start(method: LearnMethod, point: Vector[Double]): Experiment =
    Experiment(method, -1, 0, settling = true, point, Double.NaN, 0.0, high = true, 0.0, 0, Vector.empty, Vector.empty, Vector.empty)

  /** The steps' order: each MV up, then each down, twice - so the estimation part of the records (the first 70 %)
   *  moves every MV.
   *
   *  @param mvs how many MVs
   *  @return each stage's MV and direction, 1 up or -1 down
   */
  def stages(mvs: Int): Vector[(Int, Double)] =
    val round = (0 until mvs).toVector.map(i => (i, 1.0)) ++ (0 until mvs).toVector.map(i => (i, -1.0))
    round ++ round

  /** One cycle.
   *
   *  @param e      the experiment
   *  @param config the configuration
   *  @param mvs    the MVs' descriptors
   *  @param point  the learning point
   *  @param y      the CVs
   *  @param u      the MVs applied
   *  @param pv     the PVs, for the records
   *  @param s      the settings
   *  @return going on with the MVs to apply, the records or the ultimate points found, or why it is refused
   */
  def step(e: Experiment, config: PidConfig, mvs: Vector[VariableDescriptor], point: Vector[Double], y: Vector[Double],
           u: Vector[Double], pv: Vector[Double], s: ExperimentSettings): ExperimentOutcome =
    val cvs = config.cvs
    val (over, _) = LearningGuard.check(cvs, config.learnLimits, y, s.guard)
    if e.ended.isDefined then ExperimentOutcome.Going(e, point, e.ended.fold("")(_._2))
    else if e.stage < 0 then
      // Approaching the learning point, as the PRBS does.
      val near = mvs.zip(u).zip(point).forall { case ((d, now), p) => math.abs(now - p) <= 0.005 * d.range.span }
      if near then ExperimentOutcome.Going(e.copy(stage = 0, k = 0, settling = true, base = point), point, "at the learning point")
      else ExperimentOutcome.Going(e, point, "ramping to the learning point")
    else e.method match
      // Around the base fixed on arrival, as the relay and the closed-loop experiment: the learning point is recomputed
      // each cycle, and an MV without one stands at its applied value - stepped from it, it ramped (AIACE F_0129).
      case LearnMethod.Steps => steps(e, mvs, e.base, y, u, pv, cvs, s, over)
      case _                 => loop(e, config, mvs, y, u, s, over)

  private def steps(e: Experiment, mvs: Vector[VariableDescriptor], point: Vector[Double], y: Vector[Double], u: Vector[Double],
                    pv: Vector[Double], cvs: Vector[CvDescriptor], s: ExperimentSettings, over: Boolean): ExperimentOutcome =
    val plan = stages(mvs.size)
    if over then ExperimentOutcome.Refused("a learning limit is reached during the step tests: lower learn_amplitude")
    else if e.stage >= plan.size then ExperimentOutcome.Recorded(e.records)
    else
      val (i, direction) = plan(e.stage)
      val target  = point.updated(i, Excitation.inBand(mvs(i), point(i) + direction * s.amplitude / 100 * mvs(i).range.span))
      val records = e.records :+ Record(u, y, pv)
      val recent  = records.takeRight(Quiet)
      val quiet   = recent.size == Quiet && cvs.indices.forall { c =>
        val values = recent.map(_.y(c))
        values.max - values.min <= s.hysteresis * cvs(c).range.span
      }
      val done = (e.k >= Quiet && quiet) || e.k >= s.stepHold
      val next = if done then e.copy(stage = e.stage + 1, k = 0, records = records) else e.copy(k = e.k + 1, records = records)
      ExperimentOutcome.Going(next, target, s"step test ${e.stage + 1} of ${plan.size}: ${mvs(i).name} ${if direction > 0 then "up" else "down"}")

  /** The relay or the closed-loop experiment on the stage's pair: at rest first, then the gain's sign read off a first
   *  move, then the experiment proper. */
  private def loop(e: Experiment, config: PidConfig, mvs: Vector[VariableDescriptor], y: Vector[Double], u: Vector[Double],
                   s: ExperimentSettings, over: Boolean): ExperimentOutcome =
    val pairs = config.pairs
    if e.stage >= pairs.size then ExperimentOutcome.Found(e.found)
    else
      val (cvName, mvName) = pairs(e.stage)
      val (c, j) = (config.cvs.indexWhere(_.name == cvName), config.mvs.indexOf(mvName))
      val name   = if e.method == LearnMethod.Relay then "relay" else "closed-loop experiment"
      val d      = s.amplitude / 100 * mvs(j).range.span
      val band   = s.hysteresis * config.cvs(c).range.span
      def clip(v: Double) = Excitation.inBand(mvs(j), v)
      def at(v: Double) = e.base.updated(j, clip(v))
      val what = s"$name on $cvName by $mvName"
      if over then ExperimentOutcome.Refused(s"a learning limit is reached during the $what: lower learn_amplitude")
      else if e.settling then
        if e.k < Rest then ExperimentOutcome.Going(e.copy(k = e.k + 1), e.base, s"$what: waiting for the process at rest")
        else ExperimentOutcome.Going(e.copy(settling = false, k = 0, target = y(c), sign = 0.0, high = true, ys = Vector.empty), at(e.base(j) + d),
                                     s"$what: reading the gain's sign")
      else if e.k > s.cycles then
        ExperimentOutcome.Refused(s"$what: no sustained oscillation in ${s.cycles} cycles")
      else if e.sign == 0.0 then
        // The first move, up, held until the CV settles: the side it went is the gain's sign, how far its magnitude -
        // the closed-loop experiment starts at a fifth of the gain that would answer it in full.
        // Settled: quiet over the last samples within the band and within 5 % of the move - a slow process starts
        // quietly too (1/(s+1)^3 at 0.02 s passed the band alone 0.05 into its 10, measured), and uf-test's FT2 drifts
        // 3 % of its move in 10 cycles.
        val ys      = e.ys :+ y(c)
        val recent  = ys.takeRight(Quiet)
        val dy      = y(c) - e.target
        val settled = recent.size == Quiet && recent.max - recent.min <= math.min(band, 0.05 * math.abs(dy))
        if math.abs(dy) > band && settled then
          ExperimentOutcome.Going(e.copy(k = e.k + 1, sign = math.signum(dy), gain = 0.2 * d / math.abs(dy), since = 0, ys = Vector.empty,
                                         us = Vector.empty), at(e.base(j) + d), s"$what: started")
        else ExperimentOutcome.Going(e.copy(k = e.k + 1, ys = ys), at(e.base(j) + d), s"$what: reading the gain's sign")
      else
        val ys = e.ys :+ y(c)
        val t  = ys.indices.toVector.map(_ * s.ts)
        e.method match
          case LearnMethod.Relay =>
            val us = e.us :+ u(j)
            relayAnalyze(t, ys, d, band) match
              case Right(a) =>
                // Leonardo reads the gain for the relay's amplitude; an actuator at its rate limit delivers less (uf-test's
                // valves: FT1's Ku read 141 against a small-signal 48, measured) - the gain scales with the amplitude.
                nextPair(e, PairUltimate(cvName, mvName, a.ku * delivered(us, a.pu / s.ts) / d, a.pu, e.sign))
              case Left(_) =>
                relayStep(e.sign * (e.target - y(c)), RelayState(e.high), d, band) match
                  case Right((out, st)) =>
                    ExperimentOutcome.Going(e.copy(k = e.k + 1, high = st.high, ys = ys, us = us), at(e.base(j) + out), s"$what: cycle ${e.k}")
                  case Left(f) => ExperimentOutcome.Refused(s"$what: $f")
          case _ =>
            val window = ys.drop(e.since)
            sustained(window, s.ts, band) match
              case Some((pu, growing)) =>
                // A stationary oscillation is the ultimate gain's (Leonardo's stationarity holds from about 3 % below it,
                // 1/(s+1)^3); a growing one passed it since the last gain: the geometric mean of the two.
                val ku = if growing then e.gain / math.sqrt(s.factor) else e.gain
                nextPair(e, PairUltimate(cvName, mvName, ku, pu, e.sign))
              case None =>
                val raise  = ys.size - e.since >= s.hold
                val gain   = if raise then e.gain * s.factor else e.gain
                val since  = if raise then ys.size else e.since
                // Each raise bumps the setpoint by twice the band, alternately up and down, so the loop has something to
                // answer: the raises so far are the samples before the last one over the hold.
                val r      = e.target + (if (since / math.max(1, s.hold)) % 2 == 0 then 2 * band else -2 * band)
                val move   = e.sign * gain * (r - y(c))
                ExperimentOutcome.Going(e.copy(k = e.k + 1, gain = gain, since = since, ys = ys),
                                        at(e.base(j) + move), s"$what: gain ${Common.decimal("%.4g", gain)}")

  /** The next pair, from rest, with a point found. */
  private def nextPair(e: Experiment, p: PairUltimate): ExperimentOutcome =
    ExperimentOutcome.Going(e.copy(stage = e.stage + 1, k = 0, settling = true, sign = 0.0, gain = 0.0, since = 0, ys = Vector.empty,
                                   us = Vector.empty, found = e.found :+ p), e.base, s"${p.cv}: ultimate gain ${p.ku}, period ${p.pu} s")

  /** The relay amplitude an MV delivered: the square wave whose fundamental its last three periods have - `pi / 4` of
   *  that fundamental's amplitude, read by a discrete Fourier sum at the period. An ideal relay's MV gives its own
   *  amplitude back.
   *
   *  @param us     the MV's samples
   *  @param period the period, in samples
   *  @return the amplitude, in the MV's units
   */
  def delivered(us: Vector[Double], period: Double): Double =
    val m      = math.min(us.size, math.max(2, math.round(3 * period).toInt))
    val last   = us.takeRight(m)
    val mean   = last.sum / m
    val w      = 2 * math.Pi / period
    val (c, s) = last.zipWithIndex.foldLeft((0.0, 0.0)) { case ((c, s), (v, k)) => (c + (v - mean) * math.cos(w * k), s + (v - mean) * math.sin(w * k)) }
    math.Pi / 4 * 2.0 / m * math.hypot(c, s)

  /** The period of an oscillation that does not decay over a window, if the window holds one - three cycles at least,
   *  of an amplitude a tenth of the band at least - either stationary by Leonardo's reading (its default spread: below
   *  the ultimate gain an oscillation decays faster - on 1/(s+1)^3 at 0.9 Ku its amplitude spreads 23 % over three
   *  cycles) or growing: its last quarter's swing 5 % over its third quarter's, each quarter a period long at least.
   *  The cycles are read from the last ones, so the transient of the setpoint's bump at the window's start does not
   *  count. A tenth of the band: uf-test's permeate flow oscillates at FCV2's rate limit every two samples, its
   *  transmitter's damping leaving 0.0014 m3/h of it against a band of 0.01 (measured, AIACE F_0037).
   *
   *  @param window the CV's samples since the gain was last raised
   *  @param ts     the sample time, seconds
   *  @param band   the relay's half-band, in the CV's units
   *  @return the period, and whether the oscillation grows
   */
  def sustained(window: Vector[Double], ts: Double, band: Double): Option[(Double, Boolean)] =
    if window.size < 8 then None
    else
      val t = window.indices.toVector.map(_ * ts)
      def swing(v: Vector[Double]) = if v.isEmpty then 0.0 else (v.max - v.min) / 2
      relayAnalyze(t, window, 1.0, 0.0, 0.999).toOption.filter(_.amplitude >= band / 10).flatMap { a =>
        val stationary = relayAnalyze(t, window, 1.0, 0.0).isRight
        val q          = window.size / 4
        val growing    = q * ts >= a.pu && swing(window.drop(3 * q)) > 1.05 * swing(window.slice(2 * q, 3 * q))
        Option.when(stationary || growing)((a.pu, !stationary))
      }
