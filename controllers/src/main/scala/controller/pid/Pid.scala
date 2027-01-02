package it.grypho.scala.aiace
package controller
package pid

import contract.*
import identify.{ArxJson, ArxModel, Excitation, HybridPhase, Identification, LearnOutcome, LearnPhase, LearnSettings, Learner,
                 Learning, Record, RelearnSettings, StepResponse}
import it.grypho.scala.leonardo.control.{AntiWindup, DiscretisationMethod, Fopdt, FopdtMethod, Pid, PidForm, PidParams, PidState,
  TuningRule, UltimatePoint, fopdtFit, niederlinski, pidStep, pidTrack, rga, tunePid, pid as makePid}
import it.grypho.scala.leonardo.core.{Environment, _MatrixValue}

/** A setpoint loop: a setpoint CV held by one MV.
 *
 *  @param cv the CV
 *  @param mv the MV that holds it
 */
final case class PidLoop(cv: String, mv: String)

/** An override: a limit CV kept within its limit by an MV, through a min / max selector on that MV's candidates. A
 *  `within` CV's override is two loops, one per limit, each under its reference's name.
 *
 *  @param cv the limit CV
 *  @param mv the MV it overrides
 */
final case class PidOverride(cv: String, mv: String)

/** A valve-position loop (mid-ranging): a spare MV driving another MV - one a setpoint loop moves - towards a target
 *  position, so that loop keeps room to act.
 *
 *  @param mv     the spare MV
 *  @param valve  the MV whose position it drives
 *  @param target the position, in the valve's units
 */
final case class ValvePosition(mv: String, valve: String, target: Double)

/** What a PID is configured to control: data an application supplies, so the kind names no plant model.
 *
 *  @param mvs            the MVs it drives, in order
 *  @param cvs            its CVs, in order, as combinations of PVs
 *  @param setpoints      each CV's default setpoint, or limit for a limit CV, by reference (a `within` CV's two)
 *  @param loops          the setpoint loops, in priority order
 *  @param overrides      the overrides
 *  @param valvePositions the valve-position loops
 *  @param learnPoint     where Learn excites around
 *  @param learnLimits    the learning limit of each limit CV
 */
final case class PidConfig(mvs: Vector[String], cvs: Vector[CvDescriptor], setpoints: Map[String, Double],
                           loops: Vector[PidLoop], overrides: Vector[PidOverride] = Vector.empty,
                           valvePositions: Vector[ValvePosition] = Vector.empty, learnPoint: Map[String, Double] = Map.empty,
                           learnLimits: Map[String, Double] = Map.empty):

  /** The PVs the CVs combine, each once, in the CVs' order: what a record keeps beside the CVs. */
  lazy val pvs: Vector[String] = cvs.flatMap(_.terms.keys).distinct

  /** The CV and MV of every loop tuned from a pair's FOPDT: the setpoint loops, then the overrides. */
  def pairs: Vector[(String, String)] = (loops.map(l => (l.cv, l.mv)) ++ overrides.map(o => (o.cv, o.mv))).distinct

  /** Every inconsistency of the configuration, none for one a PID can run. */
  def problems: Vector[String] =
    def cv(n: String) = cvs.find(_.name == n)
    val named     = loops.map(_.cv) ++ overrides.map(_.cv)
    val primaries = loops.map(_.mv) ++ valvePositions.map(_.mv)
    named.filter(cv(_).isEmpty).map(n => s"no CV $n") ++
      (loops.map(_.mv) ++ overrides.map(_.mv) ++ valvePositions.flatMap(v => Vector(v.mv, v.valve))).distinct
        .filterNot(mvs.contains).map(n => s"no MV $n") ++
      loops.filter(l => cv(l.cv).exists(_.kind != CvKind.Setpoint)).map(l => PidConfig.notSetpoint(l.cv)) ++
      overrides.filter(o => cv(o.cv).exists(_.kind == CvKind.Setpoint)).map(o => PidConfig.notLimit(o.cv)) ++
      named.diff(named.distinct).distinct.map(n => s"CV $n has two loops") ++
      primaries.diff(primaries.distinct).distinct.map(n => s"MV $n is driven by two loops") ++
      valvePositions.filterNot(v => loops.exists(_.mv == v.valve)).map(v => PidConfig.unmoved(v.valve))

  /** The names a loop's state is kept under: a setpoint loop by its CV, an override by its CV's references (a
   *  `within` CV's two), a valve-position loop as `position:<valve>`. */
  def keys: Vector[String] =
    loops.map(_.cv) ++ overrides.flatMap(o => cvs.find(_.name == o.cv).fold(Vector(o.cv))(_.references)) ++
      valvePositions.map(v => s"position:${v.valve}")

/** The PID configuration's refusals that `kinds.json` states as rules. */
object PidConfig:

  /** A setpoint loop on a CV that is not a setpoint CV.
   *
   *  @param cv the CV
   */
  def notSetpoint(cv: String): String = s"loop $cv: not a setpoint CV"

  /** An override on a CV that is not a limit CV.
   *
   *  @param cv the CV
   */
  def notLimit(cv: String): String = s"override $cv: not a limit CV"

  /** A valve position whose valve no setpoint loop moves.
   *
   *  @param valve the valve
   */
  def unmoved(valve: String): String = s"valve position of $valve: no loop moves it"

  /** A `position_<mv>` without its target (a rule of `kinds.json`).
   *
   *  @param mv the output
   */
  def noTarget(mv: String): String = s"position_$mv needs its target"

  /** A `position_target_<mv>` without its `position_<mv>` (a rule of `kinds.json`).
   *
   *  @param mv the output
   */
  def noPosition(mv: String): String = s"no position_$mv to bring there"

/** One pair's FOPDT, read off the identified model's step response.
 *
 *  @param cv    the CV
 *  @param mv    the MV
 *  @param fopdt the model, in seconds
 */
final case class PairModel(cv: String, mv: String, fopdt: Fopdt)

/** What the PID learns - the snapshot's `model`, so a recorded run stores it: after the PRBS
 *  or the step tests, an ARX model, its steady gains and an FOPDT per tuned pair; after a relay or the closed-loop
 *  experiment, an ultimate point per tuned pair alone.
 *
 *  @param arx       the identified model, if one was
 *  @param gain      its steady gains, `gain(i)(j)` CV i from MV j
 *  @param pairs     the FOPDT of every tuned pair, with the model
 *  @param ultimates the ultimate point of every tuned pair, without it
 */
final case class PidModel(arx: Option[ArxModel], gain: Option[Vector[Vector[Double]]], pairs: Vector[PairModel],
                          ultimates: Vector[PairUltimate] = Vector.empty):
  /** A pair's FOPDT, if the model has it.
   *
   *  @param cv the pair's CV
   *  @param mv the pair's MV
   *  @return its FOPDT, none without a model or for a pair not tuned
   */
  def fopdt(cv: String, mv: String): Option[Fopdt] = pairs.find(p => p.cv == cv && p.mv == mv).map(_.fopdt)
  /** A pair's ultimate point, if the model has it.
   *
   *  @param cv the pair's CV
   *  @param mv the pair's MV
   *  @return its ultimate point, none unless a relay or closed-loop experiment found it
   */
  def ultimate(cv: String, mv: String): Option[PairUltimate] = ultimates.find(p => p.cv == cv && p.mv == mv)
  /** A pair's process gain sign: the steady gain's, else the ultimate point's.
   *
   *  @param config the configuration, which orders the gains
   *  @param cv     the pair's CV
   *  @param mv     the pair's MV
   *  @return 1, -1 or 0, none when the model knows neither
   */
  def sign(config: PidConfig, cv: String, mv: String): Option[Double] =
    gain.map(g => math.signum(g(config.cvs.indexWhere(_.name == cv))(config.mvs.indexOf(mv)))).orElse(ultimate(cv, mv).map(_.sign))

/** Reading the PID's model off an identified one. */
object PidModel:

  /** The cycles a step response runs: the steady gains are its ends. */
  val Settle = 400

  /** The model of a configuration from an identified ARX model: the steady gains, then each tuned pair's FOPDT.
   *
   *  @param arx    the identified model
   *  @param config the configuration
   *  @param ts     the sample time, seconds
   *  @return the model, or why it cannot be read
   */
  def from(arx: ArxModel, config: PidConfig, ts: Double): Either[String, PidModel] =
    for
      _     <- arx.misfit(config.cvs.size, config.mvs.size).toLeft(())
      gain  <- StepResponse.gains(arx, Settle).toRight(s"the model's step responses do not settle in $Settle cycles: no steady gain")
      pairs <- config.pairs.foldLeft(Right(Vector.empty): Either[String, Vector[PairModel]]) { case (acc, (cv, mv)) =>
                 val response = StepResponse.of(arx, config.mvs.indexOf(mv), Settle).map(_(config.cvs.indexWhere(_.name == cv)))
                 acc.flatMap(ps => fit(response, ts).left.map(why => s"$cv from $mv: $why").map(f => ps :+ PairModel(cv, mv, f)))
               }
      _     <- contradiction(gain, pairs, config).map(p => s"${p.cv} from ${p.mv}: the FOPDT's gain and the steady gain have opposite signs").toLeft(())
    yield PidModel(Some(arx), Some(gain), pairs)

  /** The model of a relay or a closed-loop experiment: the ultimate points alone.
   *
   *  @param points every tuned pair's point
   *  @return the model, without an ARX model, gains or FOPDTs
   */
  def ultimate(points: Vector[PairUltimate]): PidModel = PidModel(None, None, Vector.empty, points)

  /** An FOPDT from a unit step response `r(0) .. r(n)` sampled every `ts`, the step applied at time 0: Leonardo's
   *  two-point reading, else its least squares, else - a response that completes within about a sample, which neither
   *  can resolve (uf-test's, measured) - AIACE's sub-sample reading ([[subSample]]).
   *
   *  @param r  the response
   *  @param ts the sample time, seconds
   *  @return the model, or why none
   */
  def fit(r: Vector[Double], ts: Double): Either[String, Fopdt] =
    // One sample before the step, so the record's baseline is the rest it starts from.
    val t = (-1 until r.size).toVector.map(_ * ts)
    val y = 0.0 +: r
    val u = 0.0 +: Vector.fill(r.size)(1.0)
    fopdtFit(t, y, u, FopdtMethod.TwoPoint).orElse(fopdtFit(t, y, u, FopdtMethod.Lsq)) match
      case Right(f)      => Right(f)
      case Left(failure) => subSample(r, ts).toRight(failure.toString)

  /** The FOPDT of a response that moves within a sample: the gain its end, the dead time the whole samples before it
   *  answers, the time constant from the fraction `f` of the change the first answering sample reaches - `-ts /
   *  ln(1 - f)`, a first-order lag sampled - and `ts / ln 100` (99 % in a sample, the resolution) when it reaches all
   *  of it. None for a response that first moves against its end (an inverse response is no FOPDT).
   */
  private def subSample(r: Vector[Double], ts: Double): Option[Fopdt] =
    val k     = r.lastOption.getOrElse(0.0)
    val first = r.indexWhere(v => math.abs(v) > 1e-6 * math.abs(k))
    if !(k.isFinite && k != 0) || first < 1 then None
    else
      val f = r(first) / k
      Option.when(f > 0)(Fopdt(k, if f < 0.99 then -ts / math.log(1 - f) else ts / math.log(100), (first - 1) * ts))

  /** The pairing's check: with two setpoint loops or more, the relative gain of every pair and the Niederlinski
   *  index of the square part - the setpoint CVs from their MVs - must not be negative.
   *
   *  @param gain   the steady gains
   *  @param config the configuration
   *  @return each loop's relative gain and the index, none with fewer than two loops; or why the pairing is refused
   */
  def pairing(gain: Vector[Vector[Double]], config: PidConfig): Either[String, Option[(Vector[Double], Double)]] =
    val n = config.loops.size
    if n < 2 then Right(None)
    else
      val rows = config.loops.map(l => config.cvs.indexWhere(_.name == l.cv))
      val cols = config.loops.map(l => config.mvs.indexOf(l.mv))
      val g    = _MatrixValue(n, n, Array.tabulate(n * n)(k => gain(rows(k / n))(cols(k % n))))
      val env  = Environment()
      for
        r     <- rga(g, env).left.map(f => s"the pairing's relative gains: $f")
        lambda = (0 until n).toVector.map(i => r.toVector(i * n + i))
        bad    = config.loops.zip(lambda).filter(_._2 < 0).map((l, x) => s"${l.cv}-${l.mv} ${Common.decimal("%.3g", x)}")
        _     <- Either.cond(bad.isEmpty, (), s"pairing refused: negative relative gain (${bad.mkString(", ")})")
        ni    <- niederlinski(g, (0 until n).toVector, env).left.map(f => s"the pairing's Niederlinski index: $f")
        _     <- Either.cond(ni >= 0, (), s"pairing refused: Niederlinski index ${Common.decimal("%.3g", ni)} - the loops closed together are unstable")
      yield Some((lambda, ni))

  /** The model as an event and the status say it.
   *
   *  @param m       the model
   *  @param config  the configuration
   *  @param quality the identified model's validation error, if known
   *  @param check   the pairing's relative gains and Niederlinski index, if checked
   *  @return one line
   */
  def describe(m: PidModel, config: PidConfig, quality: Option[Double], check: Option[(Vector[Double], Double)]): String =
    val pairs = m.pairs.map(p => s"${p.cv}-${p.mv} K ${Common.decimal("%.4g", p.fopdt.k)} tau ${Common.decimal("%.3g", p.fopdt.tau)} s theta ${Common.decimal("%.3g", p.fopdt.theta)} s")
    val rgas  = check.fold("")((l, ni) => s"; relative gains ${l.map(Common.decimal("%.3f", _)).mkString(", ")}, Niederlinski ${Common.decimal("%.3f", ni)}")
    m.arx match
      case Some(arx) =>
        s"model na ${arx.na}, nb ${arx.nb}, nk ${arx.nk}; validation error ${quality.fold("-")(_.toString)} of range; ${pairs.mkString("; ")}$rgas"
      case None =>
        val points = m.ultimates.map(p => s"${p.cv}-${p.mv} Ku ${Common.decimal("%.4g", p.sign * p.ku)} Pu ${Common.decimal("%.3g", p.pu)} s")
        s"ultimate points: ${points.mkString("; ")} - no model: tune with zn-ultimate or tyreus-luyben"

  /** The model as JSON, as [[read]] reads it.
   *
   *  @param m the model
   *  @return the JSON
   */
  def write(m: PidModel): ujson.Value =
    ujson.Obj("arx" -> m.arx.fold(ujson.Null: ujson.Value)(ArxJson.write),
              "gain" -> m.gain.fold(ujson.Null: ujson.Value)(g => ujson.Arr.from(g.map(r => ujson.Arr.from(r.map(ujson.Num(_)))))),
              "pairs" -> ujson.Arr.from(m.pairs.map(p => ujson.Obj("cv" -> p.cv, "mv" -> p.mv, "k" -> p.fopdt.k, "tau" -> p.fopdt.tau,
                                                                 "theta" -> p.fopdt.theta))),
              "ultimates" -> ujson.Arr.from(m.ultimates.map(p => ujson.Obj("cv" -> p.cv, "mv" -> p.mv, "ku" -> p.ku, "pu" -> p.pu,
                                                                         "sign" -> p.sign))))

  /** A model from JSON, whole or nothing: either an ARX model whose dimensions fit the configuration, finite
   *  gains and an FOPDT for every tuned pair with a non-zero finite gain, a positive time constant and a dead time not
   *  negative, all three agreeing on the sign of every tuned pair's gain; or, without one, an ultimate point for every tuned pair with a positive finite gain and period and a
   *  sign of 1 or -1.
   *
   *  @param v      the JSON
   *  @param config the configuration
   *  @return the model, or why the JSON is not one
   */
  def read(v: ujson.Value, config: PidConfig): Either[String, PidModel] =
    val o = v.objOpt
    def present(n: String) = o.flatMap(_.get(n)).filterNot(_.isNull)
    def point(p: ujson.Value): Option[PairUltimate] =
      for
        q    <- p.objOpt
        cv   <- q.get("cv").flatMap(_.strOpt)
        mv   <- q.get("mv").flatMap(_.strOpt)
        ku   <- q.get("ku").flatMap(_.numOpt).filter(x => x.isFinite && x > 0)
        pu   <- q.get("pu").flatMap(_.numOpt).filter(x => x.isFinite && x > 0)
        sign <- q.get("sign").flatMap(_.numOpt).filter(x => x == 1 || x == -1)
      yield PairUltimate(cv, mv, ku, pu, sign)
    if present("arx").isEmpty && present("gain").isEmpty then
      for
        read   <- present("ultimates").flatMap(_.arrOpt).map(_.toVector.map(point))
                    .filter(_.forall(_.isDefined)).map(_.flatten).toRight("model.ultimates: each a cv, an mv and a valid ultimate point")
        points <- config.pairs.foldLeft(Right(Vector.empty): Either[String, Vector[PairUltimate]]) { case (acc, (cv, mv)) =>
                    acc.flatMap(ps => read.find(p => p.cv == cv && p.mv == mv).map(ps :+ _).toRight(s"model.ultimates: no point for $cv from $mv"))
                  }
      yield ultimate(points)
    else arxModel(v, config)

  /** Each tuned pair's gain must have one sign in the whole model: the loops take it from the FOPDT, the override
   *  selector from the steady gains.
   *
   *  @param gain   the steady gains
   *  @param pairs  the FOPDT of every tuned pair
   *  @param config the configuration, which orders the gains
   *  @return the first pair whose two signs differ, if any
   */
  private def contradiction(gain: Vector[Vector[Double]], pairs: Vector[PairModel], config: PidConfig): Option[PairModel] =
    pairs.find(p => math.signum(gain(config.cvs.indexWhere(_.name == p.cv))(config.mvs.indexOf(p.mv))) != math.signum(p.fopdt.k))

  /** The model with an ARX model, from JSON, whole or nothing. */
  private def arxModel(v: ujson.Value, config: PidConfig): Either[String, PidModel] =
    val o = v.objOpt
    def pair(p: ujson.Value): Option[PairModel] =
      for
        q     <- p.objOpt
        cv    <- q.get("cv").flatMap(_.strOpt)
        mv    <- q.get("mv").flatMap(_.strOpt)
        k     <- q.get("k").flatMap(_.numOpt).filter(x => x.isFinite && x != 0)
        tau   <- q.get("tau").flatMap(_.numOpt).filter(x => x.isFinite && x > 0)
        theta <- q.get("theta").flatMap(_.numOpt).filter(x => x.isFinite && x >= 0)
      yield PairModel(cv, mv, Fopdt(k, tau, theta))
    for
      arx   <- o.flatMap(_.get("arx")).flatMap(ArxJson.read).toRight("model.arx is not a model")
      _     <- arx.misfit(config.cvs.size, config.mvs.size).toLeft(())
      gain  <- o.flatMap(_.get("gain")).flatMap(_.arrOpt).map(_.toVector.map(_.arrOpt.map(_.toVector.flatMap(_.numOpt.filter(_.isFinite)))))
                 .filter(rows => rows.size == config.cvs.size && rows.forall(_.exists(_.size == config.mvs.size)))
                 .map(_.flatten).toRight(s"model.gain: ${config.cvs.size} rows of ${config.mvs.size} finite numbers")
      read  <- o.flatMap(_.get("pairs")).flatMap(_.arrOpt).map(_.toVector.map(pair))
                 .filter(_.forall(_.isDefined)).map(_.flatten).toRight("model.pairs: each a cv, an mv and a valid FOPDT")
      pairs <- config.pairs.foldLeft(Right(Vector.empty): Either[String, Vector[PairModel]]) { case (acc, (cv, mv)) =>
                 acc.flatMap(ps => read.find(p => p.cv == cv && p.mv == mv).map(ps :+ _).toRight(s"model.pairs: no FOPDT for $cv from $mv"))
               }
      own   <- StepResponse.gains(arx, Settle).toRight(s"model.arx: its step responses do not settle in $Settle cycles")
      _     <- contradiction(gain, pairs, config).orElse(contradiction(own, pairs, config))
                 .map(p => s"model: arx, gain and pairs disagree on the sign of ${p.cv} from ${p.mv}").toLeft(())
    yield PidModel(Some(arx), Some(gain), pairs)

/** A tuning rule, the `tuning_rule` parameter's choices; its label is the choice. */
enum Rule(val label: String):
  /** Skogestad's SIMC: a PI on the FOPDT. */
  case Simc extends Rule("simc")
  /** Rivera, Morari and Skogestad's IMC PID. */
  case Imc extends Rule("imc")
  /** Ziegler and Nichols' reaction curve, for `0.1 <= theta / tau <= 1`. */
  case ZnReaction extends Rule("zn-reaction")
  /** Ziegler and Nichols' ultimate-gain PID, on a pair's ultimate point. */
  case ZnUltimate extends Rule("zn-ultimate")
  /** Tyreus and Luyben's PID, on a pair's ultimate point. */
  case TyreusLuyben extends Rule("tyreus-luyben")
  /** The gains as the parameters give them. */
  case Manual extends Rule("manual")

/** The PID's settings, read from the parameters.
 *
 *  @param ts     the sample time, seconds
 *  @param rule   the tuning rule
 *  @param n      the derivative filter's divisor, `Td / N`
 *  @param b      the setpoint weight on the proportional term
 *  @param tauC   each loop's closed-loop time constant or filter, by its CV; 0 for the loop's effective dead time
 *  @param manual each loop's manual Kp, Ti (0 for no integral action) and Td, by its CV
 *  @param vpTime each valve-position loop's closed-loop time, by its valve
 *  @param derivative whether a rule's derivative action is kept; without it, its PI part alone
 *  @param structure  how the setpoint loops share their MVs
 *  @param mimoMethod the multivariable PI's design
 *  @param epsilon    the multivariable PI's integral factor, per cycle
 *  @param delta      the multivariable PI's proportional factor
 *  @param shift      the time-shared turn's cycles
 *  @param tolerance  the time-shared error, fraction of range, a loop is within when served
 */
final case class PidSettings(ts: Double, rule: Rule, n: Double, b: Double, tauC: Map[String, Double],
                             manual: Map[String, (Double, Double, Double)], vpTime: Map[String, Double],
                             derivative: Boolean = true, structure: Structure = Structure.Decentralised,
                             mimoMethod: MimoMethod = MimoMethod.Davison, epsilon: Double = 0.2, delta: Double = 0.3,
                             shift: Int = 20, tolerance: Double = 0.005)

/** The three kinds of loop. */
enum LawKind:
  /** A setpoint loop. */
  case Setpoint
  /** An override. */
  case Override
  /** A valve-position loop. */
  case Position

/** One loop as the cycle runs it.
 *
 *  @param key    its state's name ([[PidConfig.keys]])
 *  @param kind   which kind of loop
 *  @param mv     the MV it moves, by index
 *  @param cv     the CV it measures, by index; -1 for a valve-position loop
 *  @param valve  the valve whose position it measures, by index; -1 otherwise
 *  @param target the valve's target position; NaN otherwise
 *  @param pid    the controller, velocity form
 *  @param lower  for an override, whether keeping the limit means the lower of the candidates
 */
final case class Law(key: String, kind: LawKind, mv: Int, cv: Int, valve: Int, target: Double, pid: Pid, lower: Boolean)

/** The loops of a configuration under a tuning. */
object Laws:

  /** The derivative's and integral's discretisation: backward Euler, whose derivative filter is stable at any `Ts`. */
  val Method: DiscretisationMethod = DiscretisationMethod.BackwardEuler

  /** Whether an override's reference is an upper limit: an upper-limit CV's, or a `within` CV's upper one.
   *
   *  @param cv  the override's CV
   *  @param ref the reference its law is keyed by
   */
  def upper(cv: CvDescriptor, ref: String): Boolean =
    cv.kind == CvKind.UpperLimit || (cv.kind == CvKind.Within && ref == CvDescriptor.upperOf(cv.name))

  /** Every loop of the configuration, tuned: setpoint loops and overrides by the rule on their pair's FOPDT -
   *  its dead time plus half a sample, Skogestad's correction for a sampled controller, which also gives SIMC and IMC
   *  their default on a process with no dead time of its own - or by the manual gains; valve-position loops as an
   *  integral action on the valve's position, through the steady gains. Without a model a valve-position loop is
   *  idle (manual tuning), its MV held.
   *
   *  @param config the configuration
   *  @param mvs    the MVs' descriptors, in the configuration's order
   *  @param model  the model, if learnt
   *  @param s      the settings
   *  @return the loops, or why one cannot be tuned
   */
  def build(config: PidConfig, mvs: Vector[VariableDescriptor], model: Option[PidModel], s: PidSettings): Either[String, Vector[Law]] =
    def cvIndex(n: String) = config.cvs.indexWhere(_.name == n)
    def mvIndex(n: String) = config.mvs.indexOf(n)
    // Through the decoupler a loop's output is an increment the decoupler spreads, not its MV: its MV's range and rate
    // apply after, to the MVs.
    val limited  = s.structure != Structure.Decoupled
    val setpoint = config.loops.map { l =>
      params(l.cv, l.mv, model, mvs(mvIndex(l.mv)), s, s.b, limited)
        .map(p => Law(l.cv, LawKind.Setpoint, mvIndex(l.mv), cvIndex(l.cv), -1, Double.NaN, p, lower = false))
    }
    // An override's limit enters through the integral alone (setpoint weight 0): a limit moved is approached, not
    // kicked - with the proportional kick a limit lowered by 1.35 bar threw the pump 10 % in one cycle (measured).
    // A `within` CV's override is a loop per limit, each under its reference.
    val overrides = config.overrides.flatMap { o =>
      val cv = config.cvs.find(_.name == o.cv)
      cv.fold(Vector(o.cv))(_.references).map { ref =>
        params(o.cv, o.mv, model, mvs(mvIndex(o.mv)), s, 0.0, limited = true).map { p =>
          // More MV raises the CV when the process gain is positive - the model's, else the manual Kp's sign, which a
          // feedback loop shares with it.
          val rising = model.flatMap(_.sign(config, o.cv, o.mv)).fold(p.params.kp > 0)(_ > 0)
          Law(ref, LawKind.Override, mvIndex(o.mv), cvIndex(o.cv), -1, Double.NaN, p, lower = cv.exists(upper(_, ref)) == rising)
        }
      }
    }
    val positions = model.flatMap(_.gain).toVector.flatMap { g =>
      config.valvePositions.map { v =>
        val served = config.loops.find(_.mv == v.valve).fold(-1)(l => cvIndex(l.cv))
        val (gm, gv) = (g(served)(mvIndex(v.mv)), g(served)(mvIndex(v.valve)))
        val time     = s.vpTime.getOrElse(v.valve, Double.NaN)
        // The valve's move per move of the spare MV, its loop holding the CV: -gm / gv.
        val kvp = -gm / gv
        if !(kvp.isFinite && kvp != 0) then Left(s"valve position of ${v.valve}: no steady gain from ${v.mv} through ${v.valve}'s loop")
        else
          val d = mvs(mvIndex(v.mv))
          makePid(PidParams(0.0, 1.0 / (kvp * time), 0.0, 0.0, s.ts, Method, b = 1.0, c = 0.0, uMin = d.range.lo, uMax = d.range.hi,
                            rate = d.rate.getOrElse(Double.PositiveInfinity), antiWindup = AntiWindup.Off, form = PidForm.Velocity))
            .left.map(f => s"valve position of ${v.valve}: $f")
            .map(p => Law(s"position:${v.valve}", LawKind.Position, mvIndex(v.mv), -1, mvIndex(v.valve), v.target, p, lower = false))
      }
    }
    (setpoint ++ overrides ++ positions).foldLeft(Right(Vector.empty): Either[String, Vector[Law]])((acc, l) => acc.flatMap(ls => l.map(ls :+ _)))

  /** One loop's controller: the rule on the pair's FOPDT or ultimate point, or the manual gains; then the MV's range
   *  and rate, the setpoint weight `b`, derivative on the measurement, the velocity form.
   */
  private def params(name: String, mvName: String, model: Option[PidModel], mv: VariableDescriptor, s: PidSettings,
                     b: Double, limited: Boolean): Either[String, Pid] =
    val tuned: Either[String, PidParams] = s.rule match
      case Rule.Manual =>
        val (kp, ti, td) = s.manual.getOrElse(name, (0.0, 0.0, 0.0))
        if kp == 0 then Left(s"loop $name: manual tuning with kp 0 does nothing")
        else PidParams.ideal(kp, if ti > 0 then ti else Double.PositiveInfinity, td, s.n, s.ts, Method).left.map(f => s"loop $name: $f")
      case Rule.ZnUltimate | Rule.TyreusLuyben =>
        model.flatMap(_.ultimate(name, mvName))
          .toRight(s"loop $name: no ultimate point - Learn with relay or zn-closed-loop, or choose an FOPDT rule").flatMap { u =>
            val named = if s.rule == Rule.ZnUltimate then TuningRule.ZieglerNicholsUltimate else TuningRule.TyreusLuyben
            // Leonardo's rules read the ultimate gain's magnitude; the process gain's sign turns every gain.
            tunePid(UltimatePoint(u.ku, u.pu), named, s.n, s.ts, Method).left.map(why => s"loop $name: $why")
              .map(p => p.copy(kp = u.sign * p.kp, ki = u.sign * p.ki, kd = u.sign * p.kd))
          }
      case rule =>
        model.flatMap(_.fopdt(name, mvName))
          .toRight(if model.exists(_.arx.isEmpty) then s"loop $name: no FOPDT - the relay's ultimate points tune with zn-ultimate or tyreus-luyben"
                   else s"loop $name: no model to tune on").flatMap { f =>
          val tc = s.tauC.get(name).filter(_ > 0)
          val named = rule match
            case Rule.Simc => TuningRule.Simc(tc)
            case Rule.Imc  => TuningRule.Imc(tc)
            case _         => TuningRule.ZieglerNicholsStep
          tunePid(Fopdt(f.k, f.tau, f.theta + s.ts / 2), named, s.n, s.ts, Method).left.map(why => s"loop $name: $why")
        }
    // Without derivative action, the rule's PI part: on a process answering within a sample the derivative of
    // an ultimate-point rule limit-cycles at the actuators' rate (uf-test, measured).
    tuned.map(p => if s.derivative || s.rule == Rule.Manual then p else p.copy(kd = 0.0, tf = 0.0)).flatMap { p =>
      val (lo, hi, rate) =
        if limited then (mv.range.lo, mv.range.hi, mv.rate.getOrElse(Double.PositiveInfinity))
        else (Double.NegativeInfinity, Double.PositiveInfinity, Double.PositiveInfinity)
      makePid(p.copy(b = b, c = 0.0, uMin = lo, uMax = hi, rate = rate, antiWindup = AntiWindup.Off, form = PidForm.Velocity))
        .left.map(f => s"loop $name: $f")
    }

/** What a Control cycle prepares from the parameters and the model, kept by the controller while both are the same
 *  values.
 *
 *  @param parameters the parameter values it was prepared from
 *  @param model      the model it was prepared on
 *  @param settings   the settings read from them
 *  @param built      the loops' laws and the structure's coupling, or why the tuning is refused
 */
final case class PidPrepared(parameters: ParameterValues, model: Option[PidModel], settings: PidSettings,
                             built: Either[String, (Vector[Law], Coupling)])

/** The multivariable PID: an immutable value whose `step` returns the next one.
 *
 *  @param kind       its kind, with the configuration
 *  @param mvs        the MVs' descriptors, in the configuration's order
 *  @param model      what Learn identified, if anything
 *  @param quality    the model's validation error at identification, fraction of range
 *  @param mode       the mode of the last cycle
 *  @param learning   Learn in progress by the PRBS
 *  @param experiment Learn in progress by another method
 *  @param states     each loop's state after the last cycle it ran; empty after a cycle that ran none
 *  @param overriding the overrides whose candidate the selectors chose last cycle
 *  @param saturated  the setpoint loops whose MV sat at a range limit last cycle
 *  @param refusal    why the tuning was refused last cycle, if it was
 *  @param turn       time-shared: the loop served last cycle, and the cycles it has been served
 *  @param hybrid     Hybrid in progress
 *  @param relearnBy  how Hybrid re-learns: the Learn method that gave the model, prbs or steps
 *  @param last       the CVs and MVs applied of the last cycle: where autotuning's closed loop starts
 *  @param prepared   the settings, laws and coupling of the last Control cycle, kept while its parameters and model
 *                    are the same values; not in the snapshot
 */
final case class PidController(kind: PidKind, mvs: Vector[VariableDescriptor], model: Option[PidModel], quality: Option[Double],
                               mode: Mode, learning: Option[Learning] = None, states: Map[String, PidState] = Map.empty,
                               overriding: Set[String] = Set.empty, saturated: Set[String] = Set.empty,
                               refusal: Option[String] = None, experiment: Option[Experiment] = None,
                               turn: Option[(String, Int)] = None, hybrid: Option[PidRelearn] = None,
                               relearnBy: LearnMethod = LearnMethod.Prbs, last: Option[(Vector[Double], Vector[Double])] = None,
                               prepared: Option[PidPrepared] = None)
  extends Controller, tune.Tunable:

  private def config = kind.config

  def cvs: Vector[CvDescriptor] = config.cvs

  /** A set is refused when Learn's or a re-learning's records would be too many to identify. */
  override def check(values: ParameterValues): Either[Vector[ParameterFailure], Unit] =
    val failures = kind.oversized(values)
    Either.cond(failures.isEmpty, (), failures)

  /** Under new ranges: the model and the loops' states kept, the laws - whose MV limits and release margins
   *  read the ranges - built again; the quality re-expressed. */
  override def withRanges(mvRanges: Map[String, ValueRange], cvRanges: Map[String, ValueRange]): Either[String, PidController] =
    Common.ranged(mvs, cvs, mvRanges, cvRanges).map { (m, c, factor) =>
      copy(kind = PidKind(config.copy(cvs = c)), mvs = m, prepared = None, quality = quality.map(_ * factor))
    }

  /** The same controller with a model; the loops start again from the MVs applied.
   *
   *  @param m the model
   *  @param q its validation error
   *  @return the controller with the model in force
   */
  def withModel(m: PidModel, q: Option[Double]): PidController = copy(model = Some(m), quality = q, states = Map.empty)

  def tunedOn: Option[AnyRef] = model

  def autotuneSettings(values: ParameterValues): tune.AutotuneSettings = kind.autotuneSettings(values)

  def autotune(values: ParameterValues, script: tune.TuningScript, noise: Double, seed: Long,
               settings: tune.AutotuneSettings): Either[String, tune.Autotuned] =
    PidAutotune.run(this, values, script, noise, seed, settings)

  /** 10 x the settling unit, so 500 cycles, the margin
   *  [[tune.Monitor.Margin]]. */
  def monitorSettings(values: ParameterValues): tune.MonitorSettings =
    tune.MonitorSettings(tune.Monitor.Horizons * PidAutotune.SettleUnit, tune.Monitor.Margin)

  def monitorScore(t: tune.Trajectory, values: ParameterValues): Double =
    tune.Score.score(t, cvs, Map.empty, mvs, autotuneSettings(values).weights, PidAutotune.SettleUnit)

  def modelDoubt: Option[String] =
    if model.isEmpty then Some("no model") else Option.when(learning.isDefined || experiment.isDefined)("learning")

  def defaultSetpoints: Map[String, Double] = config.setpoints

  private[pid] def event(kind: EventKind, message: String) = Event.of(EventSource.Controller, kind, message)

  private[pid] def clipped(v: Vector[Double]): Values = Common.clipped(mvs, v)

  /** A cycle that runs no loop: the MVs held, the loops to start again from the MVs applied. */
  private def hold(in: StepInput, phase: String, message: String, events: Vector[Event] = Vector.empty,
                   ready: Boolean = model.isDefined): (PidController, StepOutput) =
    (copy(states = Map.empty, overriding = Set.empty, saturated = Set.empty, turn = None),
     StepOutput(in.applied, ControllerStatus(phase, quality, message, ready), events, None))

  def step(in: StepInput): (Controller, StepOutput) = stepOn(cvs.map(_.value(in.pv).getOrElse(Double.NaN)), in)

  /** One cycle on CVs given - measured, or simulated by autotuning's closed loop.
   *
   *  @param y  the CVs, in the configuration's order
   *  @param in the cycle's input
   *  @return the controller one cycle on, and the cycle's output
   */
  def stepOn(y: Vector[Double], in: StepInput): (PidController, StepOutput) =
    if in.mode == Mode.Off then
      // Off: the loops dropped, so the first cycle after starts them from the applied MVs; the model kept.
      val (held, out) = hold(in, Common.Off, Common.OffMessage)
      (held.copy(mode = Mode.Off, learning = None, experiment = None, hybrid = None), out)
    else running(y, in)

  private def running(y: Vector[Double], in: StepInput): (PidController, StepOutput) =
    val u       = mvs.map(d => in.applied.get(d.name).getOrElse(d.initial))
    val inLearn = in.mode == Mode.Learn
    val arx     = model.flatMap(_.arx)
    // Without adaptation.allowed Hybrid controls as Control does.
    val held    = in.heldInAuto(mvs.map(_.name))
    // An MV the operator holds in Auto stops Hybrid's records as Manual does.
    val stepped = in.mode == Mode.Hybrid && in.station == Station.Auto && y.forall(_.isFinite) && arx.isDefined && in.adaptation &&
                  held.isEmpty
    // A Hybrid cycle Hybrid's step does not see (Manual, a CV unmeasured, adaptation withheld) breaks its records: a
    // re-learning under way is abandoned and the window starts again, never resumed around MVs the operator has since
    // moved.
    val abandoned = in.mode == Mode.Hybrid && !stepped && hybrid.exists(_.state.phase == HybridPhase.Relearning)
    val tracked = copy(mode = in.mode, learning = if inLearn then learning else None, experiment = if inLearn then experiment else None,
                       hybrid = if stepped then hybrid else None, last = Some((y, u)))
    if inLearn && held.nonEmpty then
      // Refused (decision 2): an experiment without the held MV identifies no column for it.
      val (next, out) = tracked.hold(in, PidController.Holding,
                                     s"Learn refused: ${held.mkString(", ")} in manual - an experiment without it would identify " +
                                     "no column for it; return it to Auto")
      (next.copy(learning = None, experiment = None), out)
    else if inLearn then
      if y.forall(_.isFinite) then tracked.learn(in, y, u)
      else tracked.hold(in, PidController.Holding, "a CV is not measured this cycle")
    else if stepped then
      arx.fold(tracked.control(in, y, u))(m => PidHybrid.step(tracked, in, y, u, m, tracked.control(in, y, u)))
    else
      val (next, out) = tracked.control(in, y, u)
      if !abandoned then (next, out)
      else
        val why =
          if in.station == Station.Manual then "the operator took the MVs in Manual"
          else if held.nonEmpty then s"${held.mkString(", ")} in manual"
          else if !in.adaptation then "adaptation is not allowed"
          else "a CV is not measured"
        (next, out.copy(events = out.events :+ event(EventKind.RelearningAbandoned, s"re-learning abandoned: $why")))

  /** One Learn cycle, by the method chosen when Learn started. */
  private def learn(in: StepInput, y: Vector[Double], u: Vector[Double]): (PidController, StepOutput) =
    val method = experiment.map(_.method).orElse(learning.map(_ => LearnMethod.Prbs)).getOrElse(kind.learnMethod(in.parameters))
    if method == LearnMethod.Prbs then prbs(in, y, u) else explore(in, y, u, method)

  /** The model of a configuration from records, with its validation error and pairing check; or the event's kind and
   *  why not. */
  private def identified(records: Vector[Record], ts: Double): Either[(EventKind, String), (PidModel, Double, Option[(Vector[Double], Double)])] =
    for
      (arx, q) <- Identification.identify(records, cvs).left.map(why => (EventKind.IdentificationRefused, why))
      m        <- PidModel.from(arx, config, ts).left.map(why => (EventKind.IdentificationRefused, why))
      check    <- m.gain.fold(Right(None): Either[String, Option[(Vector[Double], Double)]])(PidModel.pairing(_, config))
                    .left.map(why => (EventKind.PairingRefused, why))
    yield (m, q, check)

  /** One Learn cycle of the step tests, the relay or the closed-loop experiment: in Auto only - they move the
   *  MVs themselves. */
  private def explore(in: StepInput, y: Vector[Double], u: Vector[Double], method: LearnMethod): (PidController, StepOutput) =
    if in.station == Station.Manual then
      val (next, out) = hold(in, PidController.Holding, s"Learn by ${method.label} needs Auto: the MVs are the operator's in Manual")
      (next.copy(experiment = None), out)
    else
      val point = Excitation.point(mvs, config.learnPoint, u)
      val pv    = config.pvs.map(n => in.pv.get(n).getOrElse(Double.NaN))
      val e     = experiment.getOrElse(Experiments.start(method, point))
      def out(next: Experiment, proposal: Vector[Double], message: String, events: Vector[Event] = Vector.empty,
              base: PidController = this) =
        (base.copy(experiment = Some(next), learning = None, states = Map.empty, overriding = Set.empty, saturated = Set.empty),
         StepOutput(clipped(proposal), ControllerStatus(next.phase.label, base.quality, message, base.model.isDefined), events, None))
      def ended(phase: LearnPhase, message: String, what: EventKind, said: String, base: PidController = this) =
        out(e.copy(ended = Some((phase, message))), point, message, Vector(event(what, said)), base)
      // Without excitation.allowed the MVs are held and the experiment waits - one under way starts again from
      // the learning point, its records being cycles in a row.
      if !in.excitation && e.ended.isEmpty then
        val restarted = e.stage >= 0
        out(if restarted then Experiments.start(method, point) else e, u, s"waiting: ${Learner.NotAllowed}",
            if restarted then Vector(event(EventKind.ExcitationPaused, s"${Learner.NotAllowed}: the ${method.label} experiment starts again"))
            else Vector.empty)
      else Experiments.step(e, config, mvs, point, y, u, pv, kind.experimentSettings(in.parameters)) match
        case ExperimentOutcome.Going(next, proposal, message) => out(next, proposal, message)
        case ExperimentOutcome.Refused(why) => ended(LearnPhase.Refusing, s"identification refused: $why", EventKind.IdentificationRefused, why)
        case ExperimentOutcome.Recorded(records) =>
          identified(records, kind.settings(in.parameters).ts) match
            case Left((what, why)) => ended(LearnPhase.Refusing, s"identification refused: $why", what, why)
            case Right((m, q, check)) =>
              val said = PidModel.describe(m, config, Some(q), check)
              ended(LearnPhase.Ready, said, EventKind.ModelIdentified, said, withModel(m, Some(q)).copy(relearnBy = method))
        case ExperimentOutcome.Found(points) =>
          val m    = PidModel.ultimate(points)
          val said = PidModel.describe(m, config, None, None)
          ended(LearnPhase.Ready, said, EventKind.ModelIdentified, said, withModel(m, None))

  /** One Learn cycle of the shared experiment, then the model read off the identified one and its
   *  pairing checked. */
  private def prbs(in: StepInput, y: Vector[Double], u: Vector[Double]): (PidController, StepOutput) =
    val settings = kind.learnSettings(in.parameters)
    val manual   = in.station == Station.Manual
    val l        = learning.fold(Learner.start(mvs.size, settings, manual))(Learner.following(_, mvs.size, settings, manual))
    val point    = Excitation.point(mvs, config.learnPoint, Learner.base(l, u))
    val pv       = config.pvs.map(n => in.pv.get(n).getOrElse(Double.NaN))
    def out(next: Learning, proposal: Vector[Double], events: Vector[Event], base: PidController = this) =
      (base.copy(learning = Some(next), states = Map.empty, overriding = Set.empty, saturated = Set.empty),
       StepOutput(if manual then in.applied else clipped(proposal),
                  ControllerStatus(next.phase.label, base.quality, Learner.message(next, settings), base.model.isDefined), events, None))
    def refused(next: Learning, what: EventKind, why: String) =
      out(next.copy(phase = LearnPhase.Refusing, message = s"identification refused: $why"), point, Vector(event(what, why)))
    Learner.advance(l, settings, mvs, cvs, config.learnLimits, point, Record(u, y, pv), in.excitation) match
      case LearnOutcome.Going(next, proposal, events) => out(next, proposal, events)
      case LearnOutcome.Complete(next) =>
        identified(next.records, kind.settings(in.parameters).ts) match
          case Left((what, why)) => refused(next, what, why)
          case Right((m, q, check)) =>
            val done = next.copy(phase = LearnPhase.Ready, message = PidModel.describe(m, config, Some(q), check))
            out(done, point, Vector(event(EventKind.ModelIdentified, done.message)), withModel(m, Some(q)).copy(relearnBy = LearnMethod.Prbs))

  /** One Control or Hybrid cycle: the loops tuned, then run if every CV they measure is. */
  private def control(in: StepInput, y: Vector[Double], u: Vector[Double]): (PidController, StepOutput) =
    // Settings, laws and coupling change only with the parameters or the model: kept while both are the same
    // values, instead of validated, tuned and coupled again every cycle.
    val sameModel = (p: PidPrepared) => p.model.fold(model.isEmpty)(m => model.exists(_ eq m))
    val p = prepared.filter(p => (p.parameters eq in.parameters) && sameModel(p)).getOrElse {
      val s = kind.settings(in.parameters)
      PidPrepared(in.parameters, model, s,
                  Laws.build(config, mvs, model, s).flatMap(laws => Structures.prepare(s, config, model).map((laws, _))))
    }
    val s = p.settings
    val (next, out) =
      if model.isEmpty && s.rule != Rule.Manual then hold(in, PidController.Refusing, "no model: Learn one, or load one, or tune by hand", ready = false)
      else p.built match
        case Left(why) =>
          val events = if refusal.contains(why) then Vector.empty else Vector(event(EventKind.TuningRefused, why))
          val (next, out) = hold(in, PidController.Holding, s"tuning refused: $why", events)
          (next.copy(refusal = Some(why)), out)
        case Right((laws, coupling)) =>
          if laws.exists(l => l.cv >= 0 && !y(l.cv).isFinite) then
            val (next, out) = hold(in, PidController.Holding, "a CV is not measured this cycle")
            (next.copy(refusal = None), out)
          else run(in, y, u, laws, s, coupling)
    (next.copy(prepared = Some(p)), out)

  /** The loops' cycle: each loop's state follows the MV applied, then steps - its increment added to that MV,
   *  within the MV's range and rate; the structure couples the setpoint loops - through the decoupler, as one
   *  multivariable PI, or one at a time; each MV takes its loop's output, then the overrides' through their
   *  selectors. */
  private def run(in: StepInput, y: Vector[Double], u: Vector[Double], laws: Vector[Law], s: PidSettings,
                  coupling: Coupling): (PidController, StepOutput) =
    def reference(l: Law) =
      if l.kind == LawKind.Position then l.target
      // A setpoint or override law is keyed by its reference: its CV's name, or a `within` CV's limit.
      else in.sp.get(l.key).orElse(config.setpoints.get(l.key)).getOrElse(y(l.cv))
    def measured(l: Law) = if l.kind == LawKind.Position then u(l.valve) else y(l.cv)
    def span(l: Law) = if l.kind == LawKind.Position then mvs(l.valve).range.span else cvs(l.cv).range.span
    // The MVs the operator holds in Auto. Their loops run and track them, as every loop does in Manual, so the
    // return to Auto goes on from their proposals - bumpless; what they propose is not applied. A loop does not act on
    // the other MVs when its MV, or the valve a valve-position loop measures, is the operator's: no decoupled share of
    // its increments, no pump driven against a valve that cannot move. Stopped instead, a loop restarted at rest on the
    // return and stepped at full rate on the error built up meanwhile (measured: 5 %/s on FCV2).
    val heldMvs  = mvs.indices.filter(j => in.station == Station.Auto && in.manual.contains(mvs(j).name)).toSet
    def acting(l: Law) = !heldMvs(l.mv) && !(l.kind == LawKind.Position && heldMvs(l.valve))
    // Time-shared: the turn kept for its cycles, then passed on (Structures.nextTurn); the overrides act every cycle.
    val nextTurn = Option.when(s.structure == Structure.TimeShared) {
      val candidates = laws.filter(l => l.kind != LawKind.Override && acting(l)).map(l => l.key -> math.abs(reference(l) - measured(l)) / span(l))
      val kept       = turn.filter((k, age) => age + 1 < s.shift && candidates.exists(_._1 == k))
      kept.map((k, age) => (k, age + 1)).orElse(Structures.nextTurn(candidates, turn.map(_._1), s.tolerance).map((_, 0)))
    }.flatten
    val mimo    = coupling match
      case Coupling.Mimo(_, _) => true
      case _                   => false
    val running = laws.filter { l =>
      l.kind == LawKind.Override || (s.structure != Structure.TimeShared || nextTurn.exists(_._1 == l.key)) &&
        !(mimo && l.kind == LawKind.Setpoint)
    }
    val stepped = running.foldLeft(Right(Vector.empty): Either[String, Vector[(Law, Double, PidState)]]) { (acc, l) =>
      acc.flatMap { done =>
        val (r, m) = (reference(l), measured(l))
        // A loop that did not run last cycle starts at rest at the MV applied: its first move is the integral's alone.
        val start = states.getOrElse(l.key, PidState(0.0, r - m, l.pid.params.b * r - m, 0.0, l.pid.params.c * r - m, u(l.mv)))
        (for
          t       <- pidTrack(l.pid, start, u(l.mv))
          (o, nx) <- pidStep(l.pid, t, r, m)
        yield done :+ ((l, o, nx))).left.map(f => s"loop ${l.key}: $f")
      }
    }
    // The setpoint loops coupled: through the decoupler each loop's increment spreads over the loops' MVs; the
    // multivariable PI computes their increments together. An output not finite (a setpoint or an applied MV that is
    // not a number) holds every MV, as a loop's own failure does.
    val setpoints = laws.filter(_.kind == LawKind.Setpoint)
    def coupled(results: Vector[(Law, Double, PidState)]): Either[String, Vector[(Law, Double, PidState)]] =
      val out = spread(results)
      out.find((_, o, _) => !o.isFinite).fold(Right(out))((l, _, _) => Left(s"loop ${l.key}: its output is not a finite number"))
    def spread(results: Vector[(Law, Double, PidState)]): Vector[(Law, Double, PidState)] = coupling match
      case Coupling.Independent => results
      case Coupling.Decouple(d) =>
        val dv = setpoints.map(l => results.find(_._1.key == l.key).filter((l, _, _) => acting(l)).fold(0.0)(_._2 - u(l.mv)))
        results.map {
          case (l, _, st) if l.kind == LawKind.Setpoint =>
            val i = setpoints.indexWhere(_.key == l.key)
            (l, u(l.mv) + dv.indices.map(k => d(i)(k) * dv(k)).sum, st)
          case other => other
        }
      case Coupling.Mimo(kp, ki) =>
        val p    = setpoints.map(l => s.b * reference(l) - y(l.cv))
        val e    = setpoints.map(l => reference(l) - y(l.cv))
        // A loop that did not run last cycle starts at rest: its first move is the integral's alone.
        val prev = setpoints.indices.map(k => states.get(setpoints(k).key).fold(p(k))(_.proportional))
        // A loop that does not act moves no other MV, as in the decoupled branch: its error, never closed, would be
        // integrated into them up to their limits. Its own MV's proposal still tracks, for the return.
        def reaches(k: Int, i: Int) = k == i || acting(setpoints(k))
        results ++ setpoints.indices.map { i =>
          val o = u(setpoints(i).mv) +
            p.indices.filter(reaches(_, i)).map(k => kp(i)(k) * (p(k) - prev(k)) + ki(i)(k) * e(k)).sum
          (setpoints(i), o, PidState(0.0, e(i), p(i), 0.0, -y(setpoints(i).cv), o))
        }
    stepped.flatMap(coupled) match
      case Left(why) =>
        val (next, out) = hold(in, PidController.Holding, why, Vector(event(EventKind.LoopFailed, why)))
        (next.copy(refusal = None), out)
      case Right(results) =>
        // A held MV takes its own loop's output as its proposal; another MV ignores a loop that does not act.
        val primary = mvs.indices.toVector.map(j => results.find((l, _, _) => l.mv == j && l.kind != LawKind.Override &&
                                                                     (acting(l) || heldMvs(j))).fold(u(j))(_._2))
        val chosen = mvs.indices.toVector.map { j =>
          results.filter((l, _, _) => l.mv == j && l.kind == LawKind.Override)
            .foldLeft(primary(j)) { case (acc, (l, o, _)) => if l.lower then math.min(acc, o) else math.max(acc, o) }
        }
        def tolerance(j: Int) = 1e-9 * mvs(j).range.span
        val won = results.collect {
          case (l, o, _) if l.kind == LawKind.Override && !heldMvs(l.mv) && math.abs(o - chosen(l.mv)) <= tolerance(l.mv) &&
                            math.abs(primary(l.mv) - chosen(l.mv)) > tolerance(l.mv) => l.key
        }.toSet
        // At its limit an override's candidate and the loop's are nearly equal and take turns (measured: every cycle or
        // two): an override stays active until its CV is clear of the limit by [[PidController.Release]] of its range.
        def clear(l: Law) =
          val (c, margin) = (cvs(l.cv), PidController.Release * cvs(l.cv).range.span)
          if Laws.upper(c, l.key) then y(l.cv) < reference(l) - margin else y(l.cv) > reference(l) + margin
        val active = won ++ overriding.filter(k => laws.exists(l => l.key == k && l.kind == LawKind.Override && !heldMvs(l.mv) && !clear(l)))
        val sat = results.collect {
          case (l, o, _) if l.kind == LawKind.Setpoint && !heldMvs(l.mv) && math.abs(o - chosen(l.mv)) <= tolerance(l.mv) &&
                            (math.abs(chosen(l.mv) - mvs(l.mv).range.lo) <= tolerance(l.mv) ||
                             math.abs(chosen(l.mv) - mvs(l.mv).range.hi) <= tolerance(l.mv)) => l.key
        }.toSet
        def mvOf(key: String) = laws.find(_.key == key).fold("")(l => mvs(l.mv).name)
        val events =
          (active -- overriding).toVector.sorted.map(k => event(EventKind.OverrideActive, s"$k's limit overrides ${mvOf(k)}")) ++
            (overriding -- active).toVector.sorted.map(k => event(EventKind.OverrideReleased, s"$k within its limit: ${mvOf(k)} back to its loop")) ++
            (sat -- saturated).toVector.sorted.map(k => event(EventKind.LoopSaturated, s"loop $k: ${mvOf(k)} at a range limit"))
        val manual  = in.station == Station.Manual
        val message = Vector(
          Option.when(manual)("Manual: tracking the applied MVs"),
          Option.when(heldMvs.nonEmpty)(s"manual: ${mvs.indices.filter(heldMvs).map(mvs(_).name).mkString(", ")}"),
          Option.when(in.mode == Mode.Hybrid && !model.exists(_.arx.isDefined))(
            "Hybrid needs a model: Learn with prbs or steps - controlling without re-learning"),
          nextTurn.map((k, _) => s"turn: $k"),
          Option.when(active.nonEmpty)(s"override active: ${active.toVector.sorted.mkString(", ")}"),
          Option.when(sat.nonEmpty)(s"saturated: ${sat.toVector.sorted.mkString(", ")}")).flatten.mkString("; ")
        val phase = if manual then PidController.Tracking else PidController.Controlling
        // Every MV within its rate from the MV applied: the decoupler's spread and the multivariable PI's increments skip
        // the loops' own limit, and autotuning's ArxLoop, which applies a proposal whole, scored them on a plant without
        // rate limits. The loops' states keep their outputs: the velocity form steps from the MV applied.
        val rated = chosen.indices.toVector.map { j =>
          val step = mvs(j).rate.fold(Double.PositiveInfinity)(_ * s.ts)
          math.max(u(j) - step, math.min(u(j) + step, chosen(j)))
        }
        // The dead-band: a move below it is not proposed. The loops track the MV applied next cycle, so a held
        // increment is dropped, not accumulated: accumulated, the integral built the move up past the dead-band, then
        // back, every few cycles - the very limit cycle the dead-band knowledge is for (measured: 40 moves in 100
        // cycles; dropped: 2, FT2 within 0.001 of its setpoint).
        val banded = Common.deadBanded(mvs, clipped(rated), Values(mvs.map(_.name).zip(u).toMap))
        (copy(states = results.map((l, _, st) => l.key -> st).toMap, overriding = active, saturated = sat, refusal = None, turn = nextTurn),
         StepOutput(banded, ControllerStatus(phase, quality, message, ready = true), events, None))

  override def hasModel: Boolean = model.isDefined

  def snapshot: ujson.Value =
    ujson.Obj("format" -> PidController.SnapshotFormat,
              "model" -> model.fold(ujson.Null: ujson.Value)(PidModel.write),
              "quality" -> quality.fold(ujson.Null: ujson.Value)(ujson.Num(_)),
              "mode" -> mode.toString,
              "states" -> ujson.Obj.from(states.toVector.sortBy(_._1).map((k, st) => k -> ujson.Arr.from(
                Vector(st.integral, st.error, st.proportional, st.derivative, st.derivativeInput, st.output).map(ujson.Num(_))))),
              "overriding" -> ujson.Arr.from(overriding.toVector.sorted.map(ujson.Str(_))),
              "saturated" -> ujson.Arr.from(saturated.toVector.sorted.map(ujson.Str(_))),
              "turn" -> turn.fold(ujson.Null: ujson.Value)((k, age) => ujson.Obj("loop" -> k, "cycles" -> age)),
              "relearn_by" -> relearnBy.label)

/** What the PID controllers share. */
object PidController:
  /** The snapshot format. It carries what Control reads - the model, the loops' states, the selectors' choices; Learn's
   *  progress is not in it, so a run exported mid-Learn starts Learn again on import. */
  val SnapshotFormat = 1
  /** The longest time-shared turn, `shift_cycles`' maximum: a restored turn is younger. */
  val MaxShift = 100000
  /** Controlling: its MVs are applied - `identify.HybridPhase`'s label. */
  val Controlling: String = identify.HybridPhase.Controlling.label
  /** In Manual: proposing, not applied. */
  val Tracking = "tracking"
  /** Holding the MVs this cycle: a CV not measured, a tuning refused. */
  val Holding = "holding"
  /** Refusing to control: no model, and no manual tuning. */
  val Refusing = "refusing"
  /** How far clear of its limit, fraction of the CV's range, a limit CV must be for its override to be released. */
  val Release = 0.01

/** The multivariable PID kind, configured with what it controls; id `pid`.
 *
 *  @param config its loops, CVs, MVs and defaults
 */
final case class PidKind(config: PidConfig) extends ControllerKind:

  def id: String   = "pid"
  def name: String = "Multivariable PID"

  import Common.*

  /** The loops tuned from a pair, by their CV: the setpoint loops and the overrides. */
  private val tuned: Vector[String] = config.pairs.map(_._1)

  val parameters: ParameterSchema = ParameterSchema(
    Vector(
      ParameterSpec("structure", "", ParameterKind.Choice(Structure.values.toVector.map(_.label)),
                    ParameterValue.Choice(Structure.Decentralised.label),
                    "decentralised: one MV per loop; decoupled: the loops through the steady gains' static decoupler; mimo-pi: " +
                      "one multivariable PI; time-shared: one loop at a time - overrides through selectors in every one"),
      ParameterSpec("mimo_method", "", ParameterKind.Choice(MimoMethod.values.toVector.map(_.label)),
                    ParameterValue.Choice(MimoMethod.Davison.label), "mimo-pi: Davison's or Penttinen and Koivo's gains"),
      // Tuned: what autotuning searches, and the manual gains an engineer sets.
      real("mimo_epsilon", "", 0.0001, 10, 0.2, "mimo-pi: the integral factor, per cycle").tuned,
      real("mimo_delta", "", 0, 10, 0.3, "mimo-pi: the proportional factor").tuned,
      ParameterSpec("shift_cycles", "cycles", ParameterKind.Integer(1, PidController.MaxShift), ParameterValue.Integer(20),
                    "time-shared: the cycles of a loop's turn").tuned,
      real("shift_tolerance", "", 0, 1, 0.005, "time-shared: the error, fraction of range, a loop is within when served"),
      ParameterSpec("tuning_rule", "", ParameterKind.Choice(Rule.values.toVector.map(_.label)), ParameterValue.Choice(Rule.Simc.label),
                    "simc: PI on each pair's FOPDT; imc: PID; zn-reaction: Ziegler-Nichols' reaction curve; zn-ultimate, " +
                      "tyreus-luyben: PID on each pair's ultimate point; manual: the gains below"),
      real("ts", "s", 0.001, 3600, 1.0, "sample time"),
      real("derivative_n", "", 1, 100, 10, "the derivative filter: its time constant Td / N"),
      ParameterSpec("derivative", "", ParameterKind.Choice(Vector("on", "off")), ParameterValue.Choice("on"),
                    "off: a rule's PI part alone, no derivative action (manual tuning keeps its td)"),
      real("setpoint_weight", "", 0, 1, 1, "the setpoint's weight b on the proportional term")) ++
      tuned.flatMap(n => Vector(
        real(s"tau_c_$n", "s", 0, 1e5, 0, s"loop $n: SIMC's closed-loop time constant, IMC's filter; 0 for the loop's dead time plus half a sample"),
        real(s"kp_$n", "", -1e6, 1e6, 0, s"loop $n, manual tuning: proportional gain, MV per CV (negative when more MV lowers the CV)"),
        real(s"ti_$n", "s", 0, 1e6, 0, s"loop $n, manual tuning: integral time; 0 for none"),
        real(s"td_$n", "s", 0, 1e6, 0, s"loop $n, manual tuning: derivative time")).map(_.tuned.per(ParameterScope.Cv(n)))) ++
      config.valvePositions.map(v => real(s"vp_time_${v.valve}", "s", 1, 1e6, 30,
                                          s"valve position: how fast ${v.mv} brings ${v.valve} back to ${v.target}")
        .per(ParameterScope.Mv(v.valve))) ++
      Vector(ParameterSpec("learn_method", "", ParameterKind.Choice(LearnMethod.values.toVector.map(_.label)),
                           ParameterValue.Choice(LearnMethod.Prbs.label),
                           "Learn: prbs (a pseudo-random experiment) or steps - a model; relay or zn-closed-loop - an ultimate point per loop")) ++
      LearnSettings.specs("Learn: excitation, % of each MV's range - the PRBS's, the steps', the relay's") ++
      Vector(real("relay_hysteresis", "", 0.0001, 0.2, 0.005,
                  "Learn: the relay's half-band, and the least move the steps and experiments read, fraction of the CV's range"),
             ParameterSpec("step_hold", "cycles", ParameterKind.Integer(10, 100000), ParameterValue.Integer(60),
                           "Learn by steps: the most cycles a step is held, settled or not"),
             real("zn_factor", "", 1.01, 2, 1.15, "Learn by zn-closed-loop: the gain's factor at each raise"),
             ParameterSpec("zn_hold", "cycles", ParameterKind.Integer(8, 100000), ParameterValue.Integer(30),
                           "Learn by zn-closed-loop: cycles at each gain")) ++
      // Hybrid and autotuning on the machinery every kind shares.
      RelearnSettings.specs("Hybrid: the least re-learn threshold, fraction of range",
                            "Hybrid: re-learning cycles (by prbs; step tests take as long as they need)") ++
      tune.AutotuneSettings.specs("autotuning: the search's budget of closed-loop simulations",
                                  "autotuning score: settling time, in units of 50 cycles"))

  // Readers of a complete set of values; each default lives in the schema alone.
  private def complete(values: ParameterValues): ParameterValues = parameters.completed(values)._1

  /** The settings a set of parameter values gives.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return what they give
   */
  def settings(values: ParameterValues): PidSettings =
    val v = complete(values)
    PidSettings(v.number("ts"), v.choice("tuning_rule").flatMap(c => Rule.values.find(_.label == c)).getOrElse(Rule.Simc),
                v.number("derivative_n"), v.number("setpoint_weight"), tuned.map(n => n -> v.number(s"tau_c_$n")).toMap,
                tuned.map(n => n -> (v.number(s"kp_$n"), v.number(s"ti_$n"), v.number(s"td_$n"))).toMap,
                config.valvePositions.map(p => p.valve -> v.number(s"vp_time_${p.valve}")).toMap,
                !v.choice("derivative").contains("off"),
                v.choice("structure").flatMap(c => Structure.values.find(_.label == c)).getOrElse(Structure.Decentralised),
                v.choice("mimo_method").flatMap(c => MimoMethod.values.find(_.label == c)).getOrElse(MimoMethod.Davison),
                v.number("mimo_epsilon"), v.number("mimo_delta"), v.count("shift_cycles"), v.number("shift_tolerance"))

  /** Learn's settings from a set of parameter values.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return what they give
   */
  def learnSettings(values: ParameterValues): LearnSettings = LearnSettings.from(complete(values))

  /** Hybrid's settings from a set of parameter values.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return what they give
   */
  def hybridSettings(values: ParameterValues): RelearnSettings = RelearnSettings.from(complete(values))

  /** Autotuning's settings from a set of parameter values.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return what they give
   */
  def autotuneSettings(values: ParameterValues): tune.AutotuneSettings = tune.AutotuneSettings.from(complete(values))

  /** The Learn method a set of parameter values chooses.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return what they give
   */
  def learnMethod(values: ParameterValues): LearnMethod =
    complete(values).choice("learn_method").flatMap(c => LearnMethod.values.find(_.label == c)).getOrElse(LearnMethod.Prbs)

  /** The step tests', the relay's and the closed-loop experiment's settings from a set of parameter values;
   *  `learn_cycles` bounds each loop's experiment.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return what they give
   */
  def experimentSettings(values: ParameterValues): ExperimentSettings =
    val v = complete(values)
    ExperimentSettings(v.number("learn_amplitude"), v.number("relay_hysteresis"), v.count("learn_cycles"), v.count("step_hold"),
                       v.number("zn_factor"), v.count("zn_hold"), v.number("ts"), v.number("learn_hysteresis"))

  /** The parameters that would have identification refuse Learn's or a re-learning's records for their number,
   *  each with the largest value it may take here: past
   *  [[it.grypho.scala.aiace.controller.identify.Identification.maxRecords]] for this configuration's CVs and MVs,
   *  Leonardo's order selection refuses them, which is known before a cycle is run. Learn by prbs records
   *  `learn_cycles` + 1 (the relay's and the closed-loop experiment's bound identifies no records); the step tests,
   *  Learn's or Hybrid's, at most `step_hold` + 1 a stage; Hybrid's re-learning by prbs `hybrid_cycles` + 1.
   *
   *  @param values the values, partial ones completed with the defaults
   *  @return a failure per parameter past its largest value, none when the set fits
   */
  def oversized(values: ParameterValues): Vector[ParameterFailure] =
    val v      = complete(values)
    val most   = Identification.maxRecords(config.cvs.size, config.mvs.size)
    val stages = Experiments.stages(config.mvs.size).size
    def over(name: String, largest: Long): Option[ParameterFailure] =
      val n = v.count(name)
      parameters.specs.find(_.name == name).map(_.kind).collect {
        case ParameterKind.Integer(lo, hi) if n > largest => ParameterFailure.OutOfRange(name, n.toDouble, lo.toDouble, math.min(hi, largest).toDouble)
      }
    Vector(Option.when(learnMethod(v) == LearnMethod.Prbs)(over("learn_cycles", most - 1L)).flatten,
           over("step_hold", most / stages - 1L),
           over("hybrid_cycles", most - 1L)).flatten

  def bind(mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
           values: ParameterValues): Either[BindFailure, Controller] =
    val missingPv = config.pvs.sorted.find(n => !pvs.exists(_.name == n))
    val missingMv = config.mvs.find(n => !mvs.exists(_.name == n))
    (config.problems.headOption, missingPv, missingMv) match
      case (Some(_), _, _) => Left(BindFailure.Unsupported(s"configuration: ${config.problems.mkString("; ")}"))
      case (_, Some(n), _) => Left(BindFailure.MissingVariable(n, VariableKind.PV))
      case (_, _, Some(n)) => Left(BindFailure.MissingVariable(n, VariableKind.MV))
      case _ =>
        (for
          _ <- parameters.validate(values)
          _ <- Some(oversized(values)).filter(_.nonEmpty).toLeft(())
        yield PidController(this, config.mvs.flatMap(n => mvs.find(_.name == n)), None, None, Mode.Control))
          .left.map(BindFailure.Parameters(_))

  def restore(snapshot: ujson.Value, mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
              values: ParameterValues): Either[RestoreFailure, Controller] =
    val o = snapshot.objOpt
    def field(n: String) = o.flatMap(_.get(n)).filterNot(_.isNull)
    def names(n: String) = field(n).fold(Right(Set.empty[String]): Either[RestoreFailure, Set[String]]) { v =>
      v.arrOpt.map(_.toVector.flatMap(_.strOpt)).filter(ns => v.arrOpt.exists(_.size == ns.size) && ns.forall(config.keys.contains))
        .map(_.toSet).toRight(RestoreFailure.Invalid(s"$n: names of this configuration's loops"))
    }
    for
      format     <- field("format").flatMap(_.numOpt).toRight(RestoreFailure.Invalid("no format"))
      _          <- Either.cond(format == PidController.SnapshotFormat, (), RestoreFailure.UnknownFormat(format.toString))
      model      <- field("model").fold(Right(None): Either[RestoreFailure, Option[PidModel]])(v =>
                      PidModel.read(v, config).map(Some(_)).left.map(RestoreFailure.Invalid(_)))
      quality    <- field("quality").fold(Right(None): Either[RestoreFailure, Option[Double]])(v =>
                      v.numOpt.filter(_.isFinite).map(Some(_)).toRight(RestoreFailure.Invalid("quality: not a finite number")))
      mode       <- field("mode").fold(Right(Mode.Control): Either[RestoreFailure, Mode])(v =>
                      v.strOpt.flatMap(s => Mode.values.find(_.toString == s)).toRight(RestoreFailure.Invalid(s"mode: ${v.render()}")))
      states     <- field("states").fold(Right(Map.empty): Either[RestoreFailure, Map[String, PidState]]) { v =>
                      val read = v.objOpt.map(_.toVector.map((k, x) => k -> x.arrOpt.map(_.toVector.flatMap(_.numOpt.filter(_.isFinite)))))
                      read.filter(_.forall((k, x) => config.keys.contains(k) && x.exists(_.size == 6)))
                        .map(_.map((k, x) => k -> x.fold(PidState(0, 0, 0, 0, 0, 0))(n => PidState(n(0), n(1), n(2), n(3), n(4), n(5)))).toMap)
                        .toRight(RestoreFailure.Invalid("states: six finite numbers per loop of this configuration"))
                    }
      overriding <- names("overriding")
      saturated  <- names("saturated")
      turn       <- field("turn").fold(Right(None): Either[RestoreFailure, Option[(String, Int)]]) { v =>
                      (for
                        k   <- v.objOpt.flatMap(_.get("loop")).flatMap(_.strOpt).filter(config.keys.contains)
                        // Younger than any turn lasts: an age past Int's range would saturate, then wrap.
                        age <- v.objOpt.flatMap(_.get("cycles")).flatMap(_.numOpt)
                                 .filter(n => n >= 0 && n < PidController.MaxShift && n == math.floor(n))
                      yield Some((k, age.toInt))).toRight(RestoreFailure.Invalid(
                        s"turn: a loop of this configuration and its cycles, fewer than ${PidController.MaxShift}"))
                    }
      relearnBy  <- field("relearn_by").fold(Right(LearnMethod.Prbs): Either[RestoreFailure, LearnMethod]) { v =>
                      v.strOpt.flatMap(l => Vector(LearnMethod.Prbs, LearnMethod.Steps).find(_.label == l))
                        .toRight(RestoreFailure.Invalid(s"relearn_by: prbs or steps, not ${v.render()}"))
                    }
      bound      <- bind(mvs, pvs, values).left.map(f => RestoreFailure.Invalid(f.toString))
      ctl        <- bound match
        case c: PidController => Right(c)
        case _                => Left(RestoreFailure.Invalid("not a PID"))
    yield ctl.copy(model = model, quality = quality, mode = mode, states = states, overriding = overriding, saturated = saturated,
                   turn = turn, relearnBy = relearnBy)
