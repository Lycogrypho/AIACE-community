package it.grypho.scala.aiace
package controller
package tune

import contract.*
import identify.ArxModel
import it.grypho.scala.leonardo.core.{Environment, Limit}
import it.grypho.scala.leonardo.optimize.{Acquisition, DerivativeFreeFailure, DerivativeFreeMethod, bayesianMinimize,
                                          minimizeDerivativeFree}
import it.grypho.scala.leonardo.probability.{DistKind, _Distribution, drawSamples}

/** Autotuning's test case (AIACE Q18, AIACE Q43): what the closed loop on the identified model is driven by. The controller
 *  defines it - a scenario is the server's - and the application converts its shipped `tuning-test` into one.
 *
 *  @param cycles    the cycles simulated
 *  @param setpoints a setpoint or limit from a cycle on
 *  @param offsets   an additive offset on a CV's measurement from a cycle on
 */
final case class TuningScript(cycles: Int, setpoints: Vector[ScriptPoint], offsets: Vector[ScriptPoint])

/** A level a test case sets: a CV's setpoint, or the offset on its measurement (AIACE F_0059: was a triple).
 *
 *  @param cycle from which cycle
 *  @param cv    the CV - for a setpoint, its reference: a `within` CV's `<cv>.lower` or `<cv>.upper` (AIACE F_0162)
 *  @param value the level
 */
final case class ScriptPoint(cycle: Int, cv: String, value: Double)

/** The weights of the score's five terms (AIACE Q18).
 *
 *  @param tracking   setpoint tracking
 *  @param move       move effort
 *  @param constraint excess over a limit
 *  @param overshoot  overshoot beyond a new setpoint
 *  @param settling   settling time after a new setpoint
 */
final case class ScoreWeights(tracking: Double, move: Double, constraint: Double, overshoot: Double, settling: Double)

/** One closed-loop run of the test case.
 *
 *  @param y      the CVs at the start of each cycle as the controller is asked to hold them: the true value plus the
 *                script's offset on its measurement, without the noise (AIACE F_0084) - scored on the true value alone,
 *                design (a) learnt to distrust its sensors, an observer frozen against the offset that left the
 *                process off its setpoints
 *  @param u      the MVs applied in each cycle
 *  @param sp     the setpoints and limits in force in each cycle, one per reference of the CVs in order
 *                ([[contract.CvDescriptor.references]]: a `within` CV has two, AIACE F_0162)
 *  @param failed whether the candidate failed in some cycle
 */
final case class Trajectory(y: Vector[Vector[Double]], u: Vector[Vector[Double]], sp: Vector[Vector[Double]], failed: Boolean)

/** What autotuning found (AIACE Q18): a tuning **best found**, never optimal.
 *
 *  @param values      the tuned parameters' values, to apply as the controller's parameters
 *  @param before      the score of the tuning in force
 *  @param after       the score of the tuning found
 *  @param evaluations the closed-loop simulations run
 *  @param converged   whether the search stopped on its own, rather than at the budget
 */
final case class Autotuned(values: ParameterValues, before: Double, after: Double, evaluations: Int, converged: Boolean):
  /** Whether the tuning found scores lower than the one in force. */
  def better: Boolean = after < before

/** Autotuning's settings.
 *
 *  @param evaluations the search's budget of closed-loop simulations
 *  @param weights     the score's weights
 *  @param afterLearn  whether to autotune when Learn identifies a model
 *  @param afterSwap   whether to autotune when Hybrid swaps the model (AIACE Q18: off by default)
 *  @param search      the search's method (AIACE F_0191): the pattern search unless a measurement says otherwise
 */
final case class AutotuneSettings(evaluations: Int, weights: ScoreWeights, afterLearn: Boolean, afterSwap: Boolean,
                                  search: SearchMethod = SearchMethod.Pattern):

  /** Whether the controller autotunes by itself (AIACE DesignNotes 13.5 D8, E5): after Learn identified a model or Hybrid
   *  swapped one, as the flags say, and only while adaptation is allowed - what a controller does by itself waits for
   *  it; an explicit request does not.
   *
   *  @param identified whether Learn identified a model this cycle
   *  @param swapped    whether Hybrid swapped one in this cycle
   *  @param adaptation whether adaptation is allowed
   */
  def selfStarted(identified: Boolean, swapped: Boolean, adaptation: Boolean): Boolean =
    adaptation && ((identified && afterLearn) || (swapped && afterSwap))

/** Autotuning's parameters, as every kind lists them (AIACE F_0143). */
object AutotuneSettings:
  import Common.*

  /** Autotuning's parameters and the score's weights, in the schema's order.
   *
   *  @param evaluations the budget's description
   *  @param settling    the settling weight's description, which names the kind's unit of time
   */
  def specs(evaluations: String, settling: String): Vector[ParameterSpec] = Vector(
    integer("autotune_evaluations", "", 1, 100000, 300, evaluations),
    flag("autotune_after_learn", true, "autotuning: at the end of Learn"),
    flag("autotune_after_swap", false, "autotuning: after Hybrid swaps the model"),
    real("score_tracking", "", 0, 1e6, 1, "autotuning score: setpoint tracking"),
    real("score_move", "", 0, 1e6, 0.1, "autotuning score: move effort"),
    real("score_constraint", "", 0, 1e6, 100, "autotuning score: limit excess"),
    real("score_overshoot", "", 0, 1e6, 0.5, "autotuning score: overshoot, fraction of the step"),
    real("score_settling", "", 0, 1e6, 0.5, settling))

  /** Autotuning's settings from a validated set of values.
   *
   *  @param v the values
   */
  def from(v: ParameterValues): AutotuneSettings =
    AutotuneSettings(v.count("autotune_evaluations"),
                     ScoreWeights(v.number("score_tracking"), v.number("score_move"), v.number("score_constraint"),
                                  v.number("score_overshoot"), v.number("score_settling")),
                     v.on("autotune_after_learn"), v.on("autotune_after_swap"))

/** One tuned variable: its parameter, bounds, and whether it is an integer (searched as is) or a real (searched on
 *  a log10 scale).
 *
 *  @param name    the parameter
 *  @param lo      the lower bound, log10 for a real
 *  @param hi      the upper bound, log10 for a real
 *  @param integer whether it is an integer parameter
 */
final case class Variable(name: String, lo: Double, hi: Double, integer: Boolean)

/** A controller that can be autotuned (AIACE F_0112): what the server needs of it, whatever its kind - the session runs
 *  the search off the run's thread and applies a better tuning as parameters.
 */
trait Tunable:

  /** The model a tuning is searched on, if there is one: compared by identity, so a tuning found on a model Hybrid
   *  has since replaced is not applied. */
  def tunedOn: Option[AnyRef]

  /** Autotuning's settings from a set of parameter values.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return the settings
   */
  def autotuneSettings(values: ParameterValues): AutotuneSettings

  /** Autotuning (AIACE Q18): the best tuning found on the test case, with the scores before and after.
   *
   *  @param values   the parameters in force
   *  @param script   the test case
   *  @param noise    the run's measurement noise, fraction of range
   *  @param seed     the noise's seed, the same for every candidate
   *  @param settings the budget and the score's weights
   *  @return what was found, or why nothing can be
   */
  def autotune(values: ParameterValues, script: TuningScript, noise: Double, seed: Long,
               settings: AutotuneSettings): Either[String, Autotuned]

  /** The performance monitor's window and margin for this kind (AIACE F_0180).
   *
   *  @param values the parameters in force
   */
  def monitorSettings(values: ParameterValues): MonitorSettings

  /** The kind's score of a window the loop achieved, with autotuning's weights: the same as its test case's, so the
   *  two compare (AIACE F_0180).
   *
   *  @param t      the window
   *  @param values the parameters in force
   */
  def monitorScore(t: Trajectory, values: ParameterValues): Double

  /** Why the model in force is not judged good enough to blame the tuning, if it is not: none yet, or learning. */
  def modelDoubt: Option[String]

  /** The setpoints and limits the configuration gives, by reference: in force where a cycle gives none. */
  def defaultSetpoints: Map[String, Double]

  /** Autotuning as a job (AIACE F_0161, AIACE F_0172): minutes long, it waits in the runtime queue's autotuning lane, one at a
   *  time, while the controller keeps controlling; its result comes back as [[Tunable.Outcome]].
   *
   *  @param id       the job's ticket
   *  @param values   the parameters in force
   *  @param script   the test case
   *  @param noise    the measurement noise, fraction of range
   *  @param seed     the noise's seed
   *  @param settings the budget and the score's weights
   */
  def autotuneJob(id: Long, values: ParameterValues, script: TuningScript, noise: Double, seed: Long,
                  settings: AutotuneSettings): Job =
    val search = () => autotune(values, script, noise, seed, settings)
    val ticket = id
    new Job:
      def id: Long       = ticket
      def lane: JobLane  = JobLane.Autotune
      // A search that finds nothing is a refused result: Job.run turns the throw into one, with its reason.
      def run(): JobOutcome = search().fold(why => throw IllegalStateException(why), Tunable.Outcome(_))

/** What autotuning as a job hands back. */
object Tunable:

  /** A job's outcome: the tuning found.
   *
   *  @param autotuned what the search found
   */
  final case class Outcome(autotuned: Autotuned) extends JobOutcome

/** A test case's levels, cycle by cycle. */
object Script:

  /** Each cycle's levels per name: `start`, then each point's value from its cycle on.
   *
   *  @param names  the names, whose order the levels follow
   *  @param cycles the cycles
   *  @param points the levels the script sets
   *  @param start  the levels before any point
   *  @return one vector per cycle
   */
  def levels(names: Vector[String], cycles: Int, points: Vector[ScriptPoint], start: Vector[Double]): Vector[Vector[Double]] =
    val byCycle = points.groupBy(_.cycle)
    (0 until cycles).scanLeft(start) { (now, k) =>
      byCycle.getOrElse(k, Vector.empty).foldLeft(now) { (acc, p) =>
        val i = names.indexOf(p.cv)
        if i < 0 then acc else acc.updated(i, p.value)
      }
    }.drop(1).toVector

  /** The test case's setpoints by cycle, one per reference of the CVs ([[contract.CvDescriptor.references]], AIACE F_0162):
   *  the script's latest at or before it, else the configuration's, else the starting CV.
   *
   *  @param cvs       the CVs
   *  @param script    the test case
   *  @param defaults  each reference's configured setpoint or limit, by name
   *  @param y0        the CVs at the start
   *  @return one vector per cycle
   */
  def setpoints(cvs: Vector[CvDescriptor], script: TuningScript, defaults: Map[String, Double], y0: Vector[Double]): Vector[Vector[Double]] =
    val refs = cvs.zip(y0).flatMap((cv, y) => cv.references.map(_ -> y))
    levels(refs.map(_._1), script.cycles, script.setpoints, refs.map((n, y) => defaults.getOrElse(n, y)))

  /** One cycle's setpoints as a step's input carries them, by reference.
   *
   *  @param cvs    the CVs
   *  @param levels the cycle's setpoints, from [[setpoints]]
   */
  def input(cvs: Vector[CvDescriptor], levels: Vector[Double]): Values = Values(cvs.flatMap(_.references).zip(levels).toMap)

  /** The test case's offsets by cycle, one per CV, from none.
   *
   *  @param cvs    the CVs
   *  @param script the test case
   *  @return one vector per cycle
   */
  def offsets(cvs: Vector[CvDescriptor], script: TuningScript): Vector[Vector[Double]] =
    levels(cvs.map(_.name), script.cycles, script.offsets, Vector.fill(cvs.size)(0.0))

  /** The standard normal draws a test case's measurement noise is made of, `cycles x cvs` of them, or zeros without
   *  noise - the same for every candidate (common random numbers), so the objective is deterministic.
   *
   *  @param cycles the cycles
   *  @param cvs    how many CVs
   *  @param noise  the noise, fraction of range; 0 for none
   *  @param seed   the seed
   *  @return the draws, or why none
   */
  def draws(cycles: Int, cvs: Int, noise: Double, seed: Long): Either[String, Vector[Double]] =
    if noise <= 0 then Right(Vector.fill(cycles * cvs)(0.0))
    else
      for
        n01 <- _Distribution.of(DistKind.Normal, Vector(0.0, 1.0)).toRight("no standard normal")
        d   <- drawSamples(n01, cycles * cvs, seed).left.map(f => s"noise: $f")
      yield d

/** The closed loop of a candidate on an identified ARX model (AIACE Q18): the model, in deviations around the controller's
 *  last CVs and applied MVs, is the plant; each CV is measured with noise of `noise` x its range plus the script's
 *  offsets; the candidate steps on the measurements, and its MVs are applied in full - its move bounds already
 *  respect the actuators' rates.
 */
object ArxLoop:

  /** One closed-loop run.
   *
   *  @tparam C     the controller's type: an immutable value, as every controller
   *  @param model  the plant: the identified model
   *  @param cvs    the CVs
   *  @param mvs    the MVs
   *  @param y0     the CVs where the loop starts
   *  @param u0     the MVs applied there
   *  @param sp     the setpoints by cycle ([[Script.setpoints]])
   *  @param off    the offsets by cycle ([[Script.offsets]])
   *  @param noise  the measurement noise, fraction of each CV's range
   *  @param draws  the standard normal draws ([[Script.draws]])
   *  @param values the candidate's parameters, passed to every step
   *  @param start  the candidate, at rest
   *  @param step   one cycle of the candidate on the measured CVs
   *  @param failed whether a cycle's output fails the candidate (a fallback)
   *  @return the trajectory, failed at the first failing cycle
   */
  def run[C](model: ArxModel, cvs: Vector[CvDescriptor], mvs: Vector[VariableDescriptor], y0: Vector[Double],
             u0: Vector[Double], sp: Vector[Vector[Double]], off: Vector[Vector[Double]], noise: Double,
             draws: Vector[Double], values: ParameterValues, start: C,
             step: (C, Vector[Double], StepInput) => (C, StepOutput), failed: StepOutput => Boolean): Trajectory =
    val ncv    = cvs.size
    val cycles = sp.size
    val as     = model.arx.a.map(m => (m.rows, m.cols, m.toVector))
    val bs     = model.arx.b.map(m => (m.rows, m.cols, m.toVector))
    def times(m: (Int, Int, Vector[Double]), v: Vector[Double]): Vector[Double] =
      val (r, c, d) = m
      Vector.tabulate(r)(i => (0 until c).foldLeft(0.0)((acc, j) => acc + d(i * c + j) * v(j)))
    def plus(a: Vector[Double], b: Vector[Double]) = a.zip(b).map(_ + _)
    val zeroY = Vector.fill(ncv)(0.0)
    val zeroU = Vector.fill(mvs.size)(0.0)
    // yd(k), ud(k): deviations from (y0, u0) of the CVs at the start of cycle k and of the MVs applied in it.
    // The CVs as held: true plus the offset in force, the last offset after the script's end.
    def held(yd: Vector[Vector[Double]]) =
      yd.zipWithIndex.map((d, k) => plus(plus(d, y0), off.lift(k).orElse(off.lastOption).getOrElse(zeroY)))
    @annotation.tailrec
    def loop(k: Int, c: C, yd: Vector[Vector[Double]], ud: Vector[Vector[Double]]): Trajectory =
      def back[A](h: Vector[A], j: Int, zero: A): A = if j >= 0 && j < h.size then h(j) else zero
      if k == cycles then Trajectory(held(yd), ud.map(plus(_, u0)), sp, failed = false)
      else
        val y        = plus(yd(k), y0)
        val measured = Vector.tabulate(ncv)(i => y(i) + noise * cvs(i).range.span * draws(k * ncv + i) + off(k)(i))
        val applied  = Values(mvs.zip(plus(back(ud, k - 1, zeroU), u0)).map((d, v) => d.name -> v).toMap)
        val in       = StepInput(k.toLong, Values(Map.empty), Script.input(cvs, sp(k)), applied, Station.Auto, Mode.Control, values)
        val (next, out) = step(c, measured, in)
        if failed(out) then Trajectory(held(yd), ud.map(plus(_, u0)), sp, failed = true)
        else
          val u    = mvs.zip(u0).map((d, base) => out.mv.get(d.name).getOrElse(base) - base)
          val ud1  = ud :+ u
          // The predictor form (Leonardo's ArxMimoModel): y[k] = sum A_i y[k-i] + sum B_l u[k-nk-l+1].
          val auto = as.zipWithIndex.map((a, i) => times(a, back(yd, k - i, zeroY)))
          val ins  = bs.zipWithIndex.map((b, l) => times(b, back(ud1, k + 1 - model.nk - l, zeroU)))
          loop(k + 1, next, yd :+ (auto ++ ins).foldLeft(zeroY)(plus), ud1)
    loop(0, start, Vector(zeroY), Vector.empty)

/** AIACE Q18's score of a trajectory. */
object Score:

  /** The band, fraction of range, a CV settles within (AIACE Q18). */
  val SettleBand = 0.02

  /** AIACE Q18's score of a trajectory, lower is better; `+inf` for a failed one. Every term is normalised and divided
   *  by the length: tracking is the mean squared setpoint error weighted by the configuration's CV weights (the
   *  user's preference, not the candidate's), **in units of the CV's largest setpoint step** - its range when it
   *  has none - so that an error of a whole step costs as much as a whole step of overshoot (AIACE F_0048: in range
   *  units it was 0.04 % of J); move effort the mean squared move, in ranges; constraint the mean squared excess
   *  over the limits, in ranges; overshoot and settling the mean over the setpoint steps, as a fraction of the
   *  step and in units of `settleUnit` cycles.
   *
   *  @param t          the trajectory
   *  @param cvs        the CVs
   *  @param cvWeights  each CV's configured weight, by name; 1 for one not named
   *  @param mvs        the MVs' descriptors
   *  @param weights    the terms' weights
   *  @param settleUnit the cycles a settling time is counted in
   *  @return the score
   */
  def score(t: Trajectory, cvs: Vector[CvDescriptor], cvWeights: Map[String, Double], mvs: Vector[VariableDescriptor],
            weights: ScoreWeights, settleUnit: Int): Double =
    val n = t.sp.size
    if t.failed || n == 0 then Double.PositiveInfinity
    else
      def span(i: Int) = cvs(i).range.span
      def y(k: Int, i: Int) = t.y(math.min(k, t.y.size - 1))(i)
      // The trajectory's setpoints are by reference (AIACE F_0162): a setpoint CV's is the one named as it.
      val refs = cvs.flatMap(_.references)
      val column = cvs.map(cv => refs.indexOf(cv.name))
      def sp(k: Int, i: Int) = t.sp(k)(column(i))
      def at(k: Int)(name: String) = Option(refs.indexOf(name)).filter(_ >= 0).map(t.sp(k)(_))
      val setpointCvs = cvs.indices.filter(cvs(_).kind == CvKind.Setpoint)
      def stepScale(i: Int) =
        val largest = (1 until n).map(k => math.abs(sp(k, i) - sp(k - 1, i))).maxOption.getOrElse(0.0)
        if largest > 0 then largest else span(i)
      val scales = setpointCvs.map(i => i -> stepScale(i)).toMap
      val tracking = (0 until n).map { k =>
        setpointCvs.map(i => cvWeights.getOrElse(cvs(i).name, 1.0) * math.pow((y(k, i) - sp(k, i)) / scales(i), 2)).sum
      }.sum / n
      val move = t.u.indices.map { k =>
        val prev = if k == 0 then t.u(0) else t.u(k - 1)
        mvs.indices.map(j => math.pow((t.u(k)(j) - prev(j)) / mvs(j).range.span, 2)).sum / math.max(1, mvs.size)
      }.sum / math.max(1, t.u.size)
      val constraint = (0 until n).map { k =>
        cvs.indices.map(i => math.pow(cvs(i).excess(y(k, i), at(k)) / span(i), 2)).sum
      }.sum / n
      // A step: a setpoint CV whose setpoint changes at cycle k, judged until its next change or the end.
      val steps = for
        i <- setpointCvs
        changes = (1 until n).filter(k => sp(k, i) != sp(k - 1, i))
        (k, end) <- changes.zip(changes.drop(1) :+ n)
      yield
        val (from, to) = (sp(k - 1, i), sp(k, i))
        val sign = math.signum(to - from)
        val over = (k until end).map(j => math.max(0.0, sign * (y(j, i) - to))).max / math.abs(to - from)
        val out  = (k until end).filter(j => math.abs(y(j, i) - to) > SettleBand * span(i))
        val settle = out.lastOption.fold(0)(j => j - k + 1).toDouble / settleUnit
        (over, settle)
      val overshoot = if steps.isEmpty then 0.0 else steps.map(_._1).sum / steps.size
      val settling  = if steps.isEmpty then 0.0 else steps.map(_._2).sum / steps.size
      weights.tracking * tracking + weights.move * move + weights.constraint * constraint +
        weights.overshoot * overshoot + weights.settling * settling

/** How autotuning searches (AIACE F_0191). */
enum SearchMethod:
  /** Leonardo's pattern search (AIACE L_0004) from the tuning in force: stops on its own when it converges. */
  case Pattern
  /** Leonardo's Bayesian optimisation (AIACE L_0006): a Gaussian-process surrogate of the score spends each evaluation where it
   *  expects the most improvement. It starts from a seeded Latin hypercube, not from the tuning in force, and runs its
   *  whole budget, at most `Limit.MaxGpPoints` evaluations. */
  case Bayesian

/** Autotuning's search (AIACE Q18, AIACE F_0028, AIACE F_0191): a pattern search or Bayesian optimisation over the tuned variables. */
object Search:

  /** A point of the search as parameters: integers rounded, log10 coordinates raised.
   *
   *  @param vars the variables
   *  @param x    the point, one coordinate per variable
   *  @return the parameters
   */
  def values(vars: Vector[Variable], x: Vector[Double]): Map[String, ParameterValue] =
    vars.zip(x).map { (v, xi) =>
      v.name -> (if v.integer then ParameterValue.Integer(math.rint(xi).toLong) else ParameterValue.Real(math.pow(10, xi)))
    }.toMap

  /** A variable's coordinate for a set of parameters: the integer as is, the real's log10, within the bounds.
   *
   *  @param v      the variable
   *  @param values the parameters, complete
   *  @return the coordinate
   */
  def coordinate(v: Variable, values: ParameterValues): Double =
    val now =
      if v.integer then values.integer(v.name).fold(v.lo)(_.toDouble)
      else math.log10(math.max(1e-12, values.real(v.name).getOrElse(1.0)))
    math.max(v.lo, math.min(v.hi, now))

  /** The search over the variables' bounds, at most `evaluations` evaluations of `f`; the budget reached still gives
   *  the best point found. Its thread interrupted, it stops at the next evaluation with an `InterruptedException` - a
   *  search of 100 000 evaluations is hours, and a reset or the operator stops it (AIACE F_0135).
   *
   *  @param vars        the variables
   *  @param x0          the start of a pattern search
   *  @param f           the objective, `+inf` for a point that fails
   *  @param evaluations the budget
   *  @param method      the method
   *  @param seed        the Bayesian optimisation's seed, for its initial design
   *  @return the point found, its value, the evaluations run and whether the search converged - or why it failed
   */
  def run(vars: Vector[Variable], x0: Vector[Double], f: Vector[Double] => Double, evaluations: Int,
          method: SearchMethod = SearchMethod.Pattern, seed: Long = 0): Either[String, (Vector[Double], Double, Int, Boolean)] =
    val checked = (x: Array[Double]) =>
      if Thread.interrupted() then throw InterruptedException("the search was stopped")
      f(x.toVector)
    method match
      case SearchMethod.Pattern =>
        val env = Environment(precision = 3).withLimit(Limit.MaxDerivativeFreeEvaluations, evaluations.toLong)
        minimizeDerivativeFree(checked, x0, vars.map(_.lo), vars.map(_.hi),
                               vars.indices.filter(vars(_).integer).toSet, DerivativeFreeMethod.PatternSearch, env) match
          case Right(m)                                            => Right((m.x, m.value, m.evaluations, true))
          case Left(DerivativeFreeFailure.MaxEvaluations(l, x, v)) => Right((x, v, l.toInt, false))
          case Left(other)                                         => Left(s"search: $other")
      case SearchMethod.Bayesian =>
        // Leonardo caps a run at 50 evaluations for the browser; here each one is a closed-loop simulation, so the
        // budget is the caller's, up to the surrogate's own cap.
        val base    = Environment(precision = 3)
        val budget  = math.max(1L, math.min(evaluations.toLong, base.limits(Limit.MaxGpPoints)))
        val env     = base.withLimit(Limit.MaxBayesianEvaluations, budget)
        val initial = math.min(budget, math.max(3L, 2L * vars.size)).toInt
        bayesianMinimize(checked, vars.map(_.lo), vars.map(_.hi), budget.toInt, initial, Acquisition.ExpectedImprovement,
                         seed, env) match
          case Right(m)  => Right((m.x, m.value, m.values.size, false))
          case Left(why) => Left(s"search: $why")
