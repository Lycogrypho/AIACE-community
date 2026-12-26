package it.grypho.scala.aiace
package controller
package pid

import contract.*
import identify.{Excitation, HybridPhase, HybridState, Identification, LearnSettings, Learner, LearningGuard, Record, Relearn}
import tune.{ArxLoop, AutotuneSettings, Autotuned, Score, ScoreWeights, Script, Search, Trajectory, TuningScript, Variable}

/** Hybrid in progress (AIACE F_0116): the time-shared machinery's state, and the step tests when Hybrid re-learns by them.
 *
 *  @param state the window, or the re-learning PRBS and its records
 *  @param steps the step tests, when the model was learnt by them
 */
final case class PidRelearn(state: HybridState, steps: Option[Experiment])

/** The PID's time-shared Hybrid (AIACE F_0116, AIACE decision C1): AIACE F_0112's machinery - the window's one-step error against the
 *  threshold, a re-learning by the last model-based Learn method around the MVs held, the candidate kept only if it
 *  predicts the re-learning's records better (AIACE Q17) and its steady gains stay near the model in force's (AIACE F_0125) - then the FOPDTs and the tuning read off the model in force, as
 *  after Learn; the loops start again at rest, so a swap is bumpless.
 */
object PidHybrid:

  /** Hybrid at the start of a control window. */
  val controlling: PidRelearn = PidRelearn(Relearn.controlling, None)

  /** One Hybrid cycle in Auto, the model having an ARX model.
   *
   *  @param ctl        the controller
   *  @param in         the cycle's input
   *  @param y          the CVs
   *  @param u          the MVs applied
   *  @param arx        the model in force's ARX model
   *  @param controlled this cycle's Control step, evaluated only when Hybrid controls
   *  @return the controller one cycle on, and the cycle's output
   */
  def step(ctl: PidController, in: StepInput, y: Vector[Double], u: Vector[Double], arx: identify.ArxModel,
           controlled: => (PidController, StepOutput)): (PidController, StepOutput) =
    val kind   = ctl.kind
    val config = kind.config
    val hs     = kind.hybridSettings(in.parameters)
    val learn  = kind.learnSettings(in.parameters)
    val pv     = config.pvs.map(n => in.pv.get(n).getOrElse(Double.NaN))
    val h      = ctl.hybrid.getOrElse(controlling)
    val record = Record(u, y, pv)
    val loopCvs = config.loops.flatMap(l => config.cvs.find(_.name == l.cv))
    val loopMvs = config.loops.flatMap(l => ctl.mvs.find(_.name == l.mv))
    def status(phase: HybridPhase, message: String) = ControllerStatus(phase.label, ctl.quality, message, ready = true)
    // The trust region (AIACE F_0125): the decoupler and the multivariable PI invert the square part of the steady gains,
    // so there a candidate must keep near the model in force's significant gains - a short noisy re-identification
    // flipped their signs and the loops diverged (measured on `valve-wear`). Loops tuned pair by pair read a pair's
    // FOPDT alone and follow the plant as it moves: a trust region there refused real changes, and Hybrid re-learnt
    // over and over.
    def strays(m: PidModel): Option[String] =
      val inverted = kind.settings(in.parameters).structure match
        case Structure.Decoupled | Structure.MimoPi         => true
        case Structure.Decentralised | Structure.TimeShared => false
      for
        gc  <- m.gain.filter(_ => inverted)
        ga  <- ctl.model.flatMap(_.gain)
        why <- Relearn.implausible(Structures.square(config, gc), Structures.square(config, ga), loopCvs, loopMvs)
      yield why
    def relearning(next: PidRelearn, proposal: Vector[Double], message: String) =
      (ctl.copy(hybrid = Some(next), states = Map.empty, overriding = Set.empty, saturated = Set.empty, turn = None),
       StepOutput(ctl.clipped(proposal), status(HybridPhase.Relearning, message), Vector.empty, None))
    // The candidate judged on the re-learning's records against the model in force (AIACE Q17), then back to control.
    def judged(records: Vector[Record], refused: Option[String]): (PidController, StepOutput) =
      val verdict = refused.toLeft(()).flatMap { _ =>
        for
          (candidate, ne) <- Identification.identify(records, config.cvs)
          oe              <- Identification.validationError(arx, records, config.cvs)
          m               <- PidModel.from(candidate, config, kind.settings(in.parameters).ts)
          _               <- m.gain.fold(Right(None): Either[String, Option[(Vector[Double], Double)]])(PidModel.pairing(_, config))
          _               <- strays(m).toLeft(())
        yield (m, ne, oe)
      }
      // The model kept is measured again (AIACE F_0125): its error on the re-learning's records, when larger, becomes its
      // reference - else the next window, judged against the old one, re-learns again on the same evidence.
      lazy val kept = ctl.copy(quality = (ctl.quality, Identification.validationError(arx, records, config.cvs).toOption) match
        case (Some(q), Some(again)) => Some(math.max(q, again))
        case (q, _)                 => q)
      val (after, what, message) = verdict match
        case Right((m, ne, oe)) if Relearn.accept(oe, ne) =>
          (ctl.withModel(m, Some(ne)), EventKind.ModelSwapped, s"new model kept: validation error $ne against the old model's $oe")
        case Right((_, ne, oe)) => (kept, EventKind.ModelKept, s"old model kept: the candidate's error $ne is not below $oe")
        case Left(why)          => (kept, EventKind.ModelKept, s"old model kept: re-identification refused - $why")
      (after.copy(hybrid = Some(controlling), states = Map.empty, overriding = Set.empty, saturated = Set.empty, turn = None),
       StepOutput(in.applied, ControllerStatus(HybridPhase.Controlling.label, after.quality, message, ready = true),
                  Vector(ctl.event(what, message)), None))
    h.state.phase match
      case HybridPhase.Relearning if !in.excitation =>
        // Excitation withdrawn (AIACE F_0163): the re-learning is abandoned, the window started again.
        val (after, out) = controlled
        (after.copy(hybrid = Some(controlling)),
         out.copy(events = out.events :+ ctl.event(EventKind.RelearningAbandoned, s"re-learning abandoned: ${Learner.NotAllowed}")))
      case HybridPhase.Relearning =>
        h.steps match
          case Some(e) =>
            // Re-learning excites by hybrid_amplitude, as the PRBS re-learning does (AIACE F_0130).
            Experiments.step(e, config, ctl.mvs, e.base, y, u, pv, kind.experimentSettings(in.parameters).copy(amplitude = hs.amplitude)) match
              case ExperimentOutcome.Going(next, proposal, message) =>
                relearning(h.copy(steps = Some(next)), proposal, s"re-learning by steps: $message")
              case ExperimentOutcome.Recorded(records) => judged(records, None)
              case ExperimentOutcome.Refused(why)      => judged(Vector.empty, Some(why))
              case ExperimentOutcome.Found(_)          => judged(Vector.empty, Some("the step tests found no model"))
          case None =>
            val s             = h.state
            val (over, clear) = LearningGuard.check(config.cvs, config.learnLimits, y, learn.hysteresis)
            val paused        = if over then true else if s.paused && clear then false else s.paused
            val proposal      = if paused then s.base else Excitation.at(ctl.mvs, s.base, hs.amplitude, s.bits, s.k, learn.bit)
            val next          = s.copy(k = if paused then s.k else s.k + 1, paused = paused, records = s.records :+ record)
            if next.records.size > hs.cycles then judged(next.records, None)
            else relearning(h.copy(state = next), proposal, s"re-learning: cycle ${next.k} of ${hs.cycles}")
      case _ =>
        val (after, out) = controlled
        val window = h.state.window :+ record
        if window.size <= hs.window then (after.copy(hybrid = Some(h.copy(state = h.state.copy(window = window)))), out)
        else
          val limit = Relearn.threshold(ctl.quality, hs.ratio, hs.threshold, hs.floor)
          Identification.oneStepError(arx, window, config.cvs) match
            case Right(error) if error > limit && !in.excitation =>
              (after.copy(hybrid = Some(controlling)), out.copy(status = out.status.copy(message =
                s"re-learning deferred: ${Learner.NotAllowed} (one-step error $error of range, above $limit)")))
            case Right(error) if error > limit && LearningGuard.check(config.cvs, config.learnLimits, y, learn.hysteresis)._1 =>
              // A re-learning above a learning limit would be refused, or pause and record nothing, the model kept and
              // the next window starting it again, forever (AIACE F_0139): deferred, the window started again.
              (after.copy(hybrid = Some(controlling)), out.copy(status = out.status.copy(message =
                s"re-learning deferred: a CV is above its learning limit (one-step error $error of range, above $limit)")))
            case Right(error) if error > limit =>
              val message = s"one-step error $error of range over the window, above $limit: re-learning by ${ctl.relearnBy.label}"
              val start   = HybridState(HybridPhase.Relearning, Vector.empty, u, 0, paused = false,
                                        Excitation.bits(ctl.mvs.size, learn.copy(cycles = hs.cycles)), Vector.empty)
              val steps   = Option.when(ctl.relearnBy == LearnMethod.Steps)(Experiments.start(LearnMethod.Steps, u))
              (after.copy(hybrid = Some(PidRelearn(start, steps))), out.copy(events = out.events :+ ctl.event(EventKind.Relearning, message)))
            case Right(error) =>
              (after.copy(hybrid = Some(controlling)),
               out.copy(status = out.status.copy(message = s"window checked: one-step error $error of range, within $limit")))
            case Left(_) => (after.copy(hybrid = Some(controlling)), out)

/** The PID's autotuning (AIACE F_0116, AIACE decision D2): AIACE F_0112's search over the PID's tuning, each candidate's closed loop run
 *  on the identified ARX model (never the plant model, AIACE O4) through the test case, with the same noise for every one.
 *  The variables follow the structure: each tuned loop's closed-loop time (SIMC's or IMC's), time-shared also its turn,
 *  the multivariable PI its two factors.
 */
object PidAutotune:

  /** The cycles a settling time is counted in, the same for every kind, so that their scores compare. */
  val SettleUnit = 50
  /** log10 of a closed-loop time's range, seconds: 0.1 .. 316 s; a loop with a model searches from its own floor up
   *  ([[floored]]). */
  val TauRange: (Double, Double) = (-1, 2.5)
  /** The time-shared turn's range, cycles. */
  val ShiftRange: (Int, Int) = (5, 100)
  /** log10 of the multivariable PI's factors' range. */
  val FactorRange: (Double, Double) = (-3, 0.5)

  /** The variables of a tuning, or why it has none to search.
   *
   *  @param kind the kind
   *  @param s    the settings in force
   *  @return the variables, or why the tuning rule or structure has none
   */
  def variables(kind: PidKind, s: PidSettings): Either[String, Vector[Variable]] =
    s.structure match
      case Structure.MimoPi =>
        Right(Vector(Variable("mimo_epsilon", FactorRange._1, FactorRange._2, integer = false),
                     Variable("mimo_delta", FactorRange._1, FactorRange._2, integer = false)))
      case structure =>
        if s.rule != Rule.Simc && s.rule != Rule.Imc then
          Left(s"autotuning searches the closed-loop times: choose the simc or imc tuning rule (now ${s.rule.label}), or mimo-pi")
        else
          Right(kind.config.pairs.map((cv, _) => Variable(s"tau_c_$cv", TauRange._1, TauRange._2, integer = false)) ++
                  Option.when(structure == Structure.TimeShared)(Variable("shift_cycles", ShiftRange._1, ShiftRange._2, integer = true)))

  /** A closed-loop time's lower bound, for a loop with an FOPDT: its dead time plus half a sample - SIMC's tight
   *  tuning, the fastest it holds robust (AIACE F_0255). A faster loop scores better only on the identified model, which
   *  Learn's PRBS, its bits several cycles long, hardly excites near the sample rate: on uf-test the search went to
   *  0.1 s for a score 0.3 % lower, and the plant model then rang every other cycle at the valves' rate limit.
   *
   *  @param v      the variable
   *  @param model  the model searched on
   *  @param config the kind's pairs
   *  @param ts     the sample time, s
   *  @return the variable, a closed-loop time's bound raised to its loop's floor
   */
  private[pid] def floored(v: Variable, model: PidModel, config: PidConfig, ts: Double): Variable =
    val cv = v.name.stripPrefix("tau_c_")
    val floor = for
      _      <- Option.when(v.name.startsWith("tau_c_"))(())
      (_, m) <- config.pairs.find(_._1 == cv)
      f      <- model.fopdt(cv, m)
    yield math.max(v.lo, math.min(v.hi, math.log10(f.theta + ts / 2)))
    floor.fold(v)(lo => v.copy(lo = lo))

  /** Where the search starts: each variable's value in force - a closed-loop time of 0 is the loop's dead time plus
   *  half a sample, as the tuning reads it. */
  private def start(vars: Vector[Variable], full: ParameterValues, model: PidModel, config: PidConfig, ts: Double): Vector[Double] =
    vars.map { v =>
      val cv = v.name.stripPrefix("tau_c_")
      val effective = for
        _      <- Option.when(v.name.startsWith("tau_c_") && full.real(v.name).forall(_ <= 0))(())
        (_, m) <- config.pairs.find(_._1 == cv)
        f      <- model.fopdt(cv, m)
      yield math.max(v.lo, math.min(v.hi, math.log10(f.theta + ts / 2)))
      effective.getOrElse(Search.coordinate(v, full))
    }

  /** Whether a candidate's cycle fails it: a tuning refused or a loop failed, or a cycle not controlling. */
  private def fails(out: StepOutput): Boolean =
    out.events.exists(e => e.is(EventKind.TuningRefused) || e.is(EventKind.LoopFailed)) || out.status.phase != PidController.Controlling

  /** A candidate's closed loop on the identified model, from the CVs and MVs of the controller's last cycle.
   *
   *  @param ctl    the controller
   *  @param values the candidate's parameters
   *  @param script the test case
   *  @param noise  the measurement noise, fraction of range
   *  @param seed   the noise's seed
   *  @return the trajectory, or why there is none (no model, no history)
   */
  def simulate(ctl: PidController, values: ParameterValues, script: TuningScript, noise: Double,
               seed: Long): Either[String, Trajectory] =
    for
      arx      <- ctl.model.flatMap(_.arx).toRight("autotuning needs a model: Learn with prbs or steps")
      (y0, u0) <- ctl.last.filter(_._1.forall(_.isFinite)).toRight("no measured CVs yet: run a cycle first")
      draws    <- Script.draws(script.cycles, ctl.cvs.size, noise, seed)
    yield
      val start = ctl.copy(mode = Mode.Control, learning = None, experiment = None, hybrid = None, states = Map.empty,
                           overriding = Set.empty, saturated = Set.empty, refusal = None, turn = None)
      ArxLoop.run(arx, ctl.cvs, ctl.mvs, y0, u0, Script.setpoints(ctl.cvs, script, ctl.kind.config.setpoints, y0),
                  Script.offsets(ctl.cvs, script), noise, draws, values, start, (c, m, in) => c.stepOn(m, in), fails)

  /** The score of one set of parameters on the test case, `+inf` for one the kind refuses.
   *
   *  @param ctl     the controller
   *  @param values  the candidate's parameters
   *  @param script  the test case
   *  @param noise   the measurement noise, fraction of range
   *  @param seed    the noise's seed
   *  @param weights the score's weights
   *  @return the score, or why the closed loop cannot run
   */
  def objective(ctl: PidController, values: ParameterValues, script: TuningScript, noise: Double, seed: Long,
                weights: ScoreWeights): Either[String, Double] =
    if ctl.kind.parameters.validate(values).isLeft then Right(Double.PositiveInfinity)
    else simulate(ctl, values, script, noise, seed).map(Score.score(_, ctl.cvs, Map.empty, ctl.mvs, weights, SettleUnit))

  /** Autotuning: a pattern search from the tuning in force over [[variables]]; the budget reached still gives the best
   *  point found.
   *
   *  @param ctl      the controller, with a model and a cycle of history
   *  @param values   its parameters in force
   *  @param script   the test case
   *  @param noise    the run's measurement noise, fraction of range
   *  @param seed     the noise's seed
   *  @param settings the budget and the score's weights
   *  @return the best tuning found and its score against the one in force, or why there is no search
   */
  def run(ctl: PidController, values: ParameterValues, script: TuningScript, noise: Double, seed: Long,
          settings: AutotuneSettings): Either[String, Autotuned] =
    for
      full   <- ctl.kind.parameters.validate(values).left.map(fs => s"the parameters in force: ${fs.mkString(", ")}")
      model  <- ctl.model.filter(_.arx.isDefined).toRight("autotuning needs a model: Learn with prbs or steps")
      s       = ctl.kind.settings(full)
      free   <- variables(ctl.kind, s)
      vars    = free.map(floored(_, model, ctl.kind.config, s.ts))
      before <- objective(ctl, values, script, noise, seed, settings.weights)
      _      <- Either.cond(before.isFinite, (), "the tuning in force fails on the test case")
      found  <- Search.run(vars, start(vars, full, model, ctl.kind.config, s.ts),
                           x => objective(ctl, ParameterValues(values.byName ++ Search.values(vars, x)), script, noise, seed, settings.weights)
                             .getOrElse(Double.PositiveInfinity), settings.evaluations, settings.search, seed)
    yield
      val (x, after, evaluations, converged) = found
      Autotuned(ParameterValues(Search.values(vars, x)), before, after, evaluations, converged)
