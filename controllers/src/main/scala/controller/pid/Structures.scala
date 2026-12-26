package it.grypho.scala.aiace
package controller
package pid

import identify.StepResponse
import it.grypho.scala.leonardo.control.{MimoPiMethod, mimoPi, staticDecoupler}
import it.grypho.scala.leonardo.core.{Environment, _MatrixValue}

/** How the PID's setpoint loops share their MVs (AIACE F_0111, AIACE F_0115), the `structure` parameter's choices; its label is the
 *  choice. Overrides and valve-position loops act the same in every one, after it. */
enum Structure(val label: String):
  /** One MV per loop, each loop on its own (AIACE decision A1). */
  case Decentralised extends Structure("decentralised")
  /** The loops through the static decoupler of the steady gains: each loop sees its own pair alone. */
  case Decoupled extends Structure("decoupled")
  /** One multivariable PI on the square part - Davison's or Penttinen and Koivo's. */
  case MimoPi extends Structure("mimo-pi")
  /** One loop at a time, each for `shift_cycles` cycles, the others' MVs held. */
  case TimeShared extends Structure("time-shared")

/** The multivariable PI's design, the `mimo_method` parameter's choices; its label is the choice. */
enum MimoMethod(val label: String):
  /** Davison's: `Kp = delta G0^-1`, `Ki = epsilon G0^-1`. */
  case Davison extends MimoMethod("davison")
  /** Penttinen and Koivo's: `Kp = delta (CB)^-1`, `Ki = epsilon G0^-1`, CB the first Markov parameter. */
  case PenttinenKoivo extends MimoMethod("penttinen-koivo")

/** What a structure computes once per model and tuning, for the cycle to apply. */
enum Coupling:
  /** Each loop on its own MV (decentralised, time-shared). */
  case Independent
  /** The static decoupler: loop k's increment moves loop i's MV by `d(i)(k)` of it.
   *
   *  @param d the decoupler, the setpoint loops' MVs by the setpoint loops, in the loops' order
   */
  case Decouple(d: Vector[Vector[Double]])
  /** The multivariable PI, increments `kp (p - p') + ki e`, `p = b r - y` and `e = r - y` per setpoint loop.
   *
   *  @param kp the proportional gains, the loops' MVs by the loops' CVs
   *  @param ki the integral gains per cycle, the same shape
   */
  case Mimo(kp: Vector[Vector[Double]], ki: Vector[Vector[Double]])

/** The structures' mathematics around Leonardo's (AIACE F_0115): the square part, the decoupler, the multivariable PI's
 *  gains and the time-shared turn. */
object Structures:

  /** The square part of the steady gains: the setpoint loops' CVs by their MVs, in the loops' order.
   *
   *  @param config the configuration, which names the loops
   *  @param gain   the steady gains, `gain(i)(j)` CV i from MV j
   *  @return the loops' gains, n by n for n loops
   */
  def square(config: PidConfig, gain: Vector[Vector[Double]]): _MatrixValue =
    val n    = config.loops.size
    val rows = config.loops.map(l => config.cvs.indexWhere(_.name == l.cv))
    val cols = config.loops.map(l => config.mvs.indexOf(l.mv))
    _MatrixValue(n, n, Array.tabulate(n * n)(k => gain(rows(k / n))(cols(k % n))))

  private def rows(m: _MatrixValue): Vector[Vector[Double]] = m.toVector.grouped(m.cols).toVector

  /** What a structure needs, prepared: the decoupler or the multivariable PI's gains on the model's steady gains, none
   *  for the others.
   *
   *  @param s      the settings
   *  @param config the configuration
   *  @param model  the model, if any
   *  @return the coupling, or why the structure cannot run
   */
  def prepare(s: PidSettings, config: PidConfig, model: Option[PidModel]): Either[String, Coupling] =
    s.structure match
      case Structure.Decentralised | Structure.TimeShared => Right(Coupling.Independent)
      case structure =>
        val env = Environment()
        model.flatMap(_.gain).toRight(s"the ${structure.label} structure needs a model: Learn with prbs or steps").flatMap { gain =>
          val g0 = square(config, gain)
          structure match
            case Structure.Decoupled =>
              staticDecoupler(g0, config.loops.indices.toVector, env).left.map(f => s"the decoupler: $f").map(d => Coupling.Decouple(rows(d)))
            case _ =>
              for
                method <- s.mimoMethod match
                            case MimoMethod.Davison => Right(MimoPiMethod.Davison)
                            case MimoMethod.PenttinenKoivo =>
                              model.flatMap(_.arx).toRight("penttinen-koivo needs the identified model")
                                .map(arx => MimoPiMethod.PenttinenKoivo(markov(config, arx)))
                gains  <- mimoPi(g0, method, s.epsilon, s.delta, env).left.map(f => s"the multivariable PI: $f")
              yield Coupling.Mimo(rows(gains.kp), rows(gains.ki))
        }

  /** The first Markov parameter `CB` of the square part: each step response's first non-zero sample, at the identified
   *  model's delay `nk` - read at 1 whatever the delay, a model of `nk = 2` gave a zero, singular `CB` (AIACE F_0128). */
  private def markov(config: PidConfig, arx: identify.ArxModel): _MatrixValue =
    val n = config.loops.size
    val responses = config.loops.map(l => StepResponse.of(arx, config.mvs.indexOf(l.mv), arx.nk + 1))
    val rows      = config.loops.map(l => config.cvs.indexWhere(_.name == l.cv))
    _MatrixValue(n, n, Array.tabulate(n * n)(k => responses(k % n)(arx.nk)(rows(k / n))))

  /** The time-shared turn (AIACE Q55): the loop with the largest error as a fraction of its range, ties in the
   *  candidates' order (their priority); the loop just served goes last unless it alone is outside the tolerance.
   *
   *  @param candidates each loop's key and error, fraction of range, in priority order
   *  @param current    the loop just served, if any
   *  @param tolerance  the error, fraction of range, a loop is within when served
   *  @return the next loop's key; none without candidates
   */
  def nextTurn(candidates: Vector[(String, Double)], current: Option[String], tolerance: Double): Option[String] =
    val others = candidates.filterNot((k, _) => current.contains(k))
    val alone  = current.exists(c => candidates.exists((k, e) => k == c && e > tolerance)) && others.forall(_._2 <= tolerance)
    if alone || others.isEmpty then current.orElse(candidates.headOption.map(_._1))
    else Some(others.zipWithIndex.maxBy((ke, i) => (ke._2, -i))._1._1)
