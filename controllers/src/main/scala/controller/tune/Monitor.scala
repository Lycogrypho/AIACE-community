package it.grypho.scala.aiace
package controller
package tune

import contract.*

/** The performance monitor's window and margin, one pair per kind (AIACE F_0180, AIACE DesignNotes 13.5 E8).
 *
 *  @param window the cycles scored together
 *  @param margin how much worse than promised a window may score before it is degraded: 0.5 is 50 % worse
 */
final case class MonitorSettings(window: Int, margin: Double)

/** What a tuning promised: its score on autotuning's test case, on the model it was searched on.
 *
 *  @param score  the score
 *  @param on     the model, compared by identity: a promise made on a model since replaced holds no more
 *  @param tuning the tuned parameters' values it is the promise of: a cycle under other values is not judged by it
 */
final case class Promise(score: Double, on: AnyRef, tuning: ParameterValues):
  /** Whether the parameters in force are the tuning promised.
   *
   *  @param values the parameters in force
   */
  def holds(values: ParameterValues): Boolean = tuning.byName.forall((n, v) => values.byName.get(n).contains(v))

/** One cycle as the monitor scores it.
 *
 *  @param y  the CVs as held, in the CVs' order
 *  @param u  the MVs applied, in the MVs' order
 *  @param sp the setpoints and limits, one per reference of the CVs ([[contract.CvDescriptor.references]])
 */
final case class MonitorSample(y: Vector[Double], u: Vector[Double], sp: Vector[Double])

/** A window's verdict. */
enum Verdict:
  /** The loop scored worse than promised by more than the margin: autotuning is advised.
   *
   *  @param achieved the window's score
   *  @param promised the promise's
   */
  case Degraded(achieved: Double, promised: Double)
  /** The loop kept its promise, within the margin. */
  case Fine(achieved: Double, promised: Double)
  /** The window is no tuning's fault, so not judged: an MV at a range bound, a limit active, a cycle out of Control.
   *
   *  @param reason the first excuse met
   */
  case Excused(reason: String)

/** The performance monitor (AIACE F_0180): over windows of [[MonitorSettings.window]] cycles, the loop's achieved score -
 *  the kind's own, with autotuning's weights - against the score the tuning in force promised on autotuning's test
 *  case. A window ends with a verdict and the next starts empty; without a promise, or once the model it was made on is
 *  replaced, there is none. Immutable: [[observe]] returns the next monitor.
 *
 *  @param promise the promise in force, if any
 *  @param cycles  the window's cycles so far
 *  @param samples their samples, none once the window is excused
 *  @param excuse  why the window cannot be judged, if something already excused it
 */
final case class Monitor(promise: Option[Promise] = None, cycles: Int = 0, samples: Vector[MonitorSample] = Vector.empty,
                         excuse: Option[String] = None):

  /** A fresh window under a new promise.
   *
   *  @param p the promise
   */
  def promised(p: Promise): Monitor = Monitor(Some(p))

  /** One cycle observed.
   *
   *  @param sample   the cycle, or what it lacks
   *  @param excused  why the cycle does not count, if it does not: not in Auto, not controlling, no model judged good
   *  @param model    the controller's model in force
   *  @param values   the controller's parameters in force
   *  @param cvs      the CVs
   *  @param mvs      the MVs
   *  @param settings the window and margin
   *  @param score    the kind's score of a window
   *  @return the next monitor, and the verdict when the cycle ends a window
   */
  def observe(sample: Either[String, MonitorSample], excused: Option[String], model: Option[AnyRef], values: ParameterValues,
              cvs: Vector[CvDescriptor], mvs: Vector[VariableDescriptor], settings: MonitorSettings,
              score: Trajectory => Double): (Monitor, Option[Verdict]) =
    promise.filter(p => model.exists(_ eq p.on)) match
      case None => (Monitor(), None)
      case Some(p) =>
        val retuned = Option.when(!p.holds(values))("the tuning in force is not the one autotuning scored")
        val why = excuse.orElse(excused).orElse(retuned)
          .orElse(sample.fold(Some(_), Monitor.excuse(_, cvs, mvs)))
        // A window already excused is never scored: its cycles are counted, its samples not kept.
        val all = if why.isDefined then Vector.empty else samples ++ sample.toOption
        if cycles + 1 < settings.window then (copy(cycles = cycles + 1, samples = all, excuse = why), None)
        else
          val verdict = why.fold {
            val achieved = score(Trajectory(all.map(_.y), all.map(_.u), all.map(_.sp), failed = false))
            if achieved > p.score * (1 + settings.margin) then Verdict.Degraded(achieved, p.score)
            else Verdict.Fine(achieved, p.score)
          }(Verdict.Excused(_))
          (Monitor(Some(p)), Some(verdict))

/** Making samples and judging excuses. */
object Monitor:

  /** How near a bound, a fraction of the range, an MV is saturated or a limit active. */
  val Near = 0.005

  /** The margin of every kind shipped (decision 2 of AIACE F_0180): a window 50 % worse than promised is degraded. */
  val Margin = 0.5

  /** The window in prediction horizons, for a kind that has one (decision 2 of AIACE F_0180: the last 10 x Np cycles). */
  val Horizons = 10

  /** A cycle's sample, or the first value it lacks: every CV's, every MV's and every setpoint's, finite - a
   *  reference the cycle does not give, or gives not finite, takes the configuration's default, if finite (AIACE F_0225). A
   *  limit without either is no limit - infinite, on its side; a setpoint without either is lacking.
   *
   *  @param cvs      the CVs
   *  @param mvs      the MVs
   *  @param pv       the PVs the controller was given
   *  @param sp       the setpoints and limits, by reference
   *  @param applied  the MVs applied
   *  @param defaults the configuration's setpoints and limits, by reference
   */
  def sample(cvs: Vector[CvDescriptor], mvs: Vector[VariableDescriptor], pv: Values, sp: Values, applied: Values,
             defaults: Map[String, Double] = Map.empty): Either[String, MonitorSample] =
    val inf = Double.PositiveInfinity
    def unset(c: CvDescriptor, ref: String): Option[Double] = c.kind match
      case CvKind.Setpoint   => None
      case CvKind.UpperLimit => Some(inf)
      case CvKind.LowerLimit => Some(-inf)
      case CvKind.Within     => Some(if ref == CvDescriptor.lowerOf(c.name) then -inf else inf)
    val y = cvs.map(c => c.name -> c.value(pv).filter(_.isFinite))
    val u = mvs.map(m => m.name -> applied.get(m.name).filter(_.isFinite))
    val s = cvs.flatMap(c => c.references.map(r => s"the setpoint or limit $r" -> sp.get(r).filter(_.isFinite).orElse(defaults.get(r).filter(_.isFinite)).orElse(unset(c, r))))
    (y ++ u ++ s).collectFirst { case (name, None) => s"no value of $name" }
      .toLeft(MonitorSample(y.flatMap(_._2), u.flatMap(_._2), s.flatMap(_._2)))

  /** Why a cycle is no tuning's fault, if it is not: an MV saturated - at a range bound while a setpoint CV is off its
   *  setpoint by more than [[Score.SettleBand]]: an MV parked at a bound while the CVs are held is no saturation -, or a
   *  limit CV at or past its limit.
   *
   *  @param s   the cycle
   *  @param cvs the CVs
   *  @param mvs the MVs
   */
  def excuse(s: MonitorSample, cvs: Vector[CvDescriptor], mvs: Vector[VariableDescriptor]): Option[String] =
    val refs = cvs.flatMap(_.references)
    def at(name: String) = Option(refs.indexOf(name)).filter(_ >= 0).map(s.sp(_))
    val off = cvs.zip(s.y).exists { (c, y) =>
      c.kind == CvKind.Setpoint && at(c.name).exists(sp => math.abs(y - sp) > Score.SettleBand * c.range.span)
    }
    val saturated = mvs.zip(s.u).collectFirst {
      case (m, u) if off && (u <= m.range.lo + Near * m.range.span || u >= m.range.hi - Near * m.range.span) =>
        s"${m.name} saturated"
    }
    def active = cvs.zip(s.y).collectFirst {
      case (c, y) if c.kind != CvKind.Setpoint &&
                     Vector(-Near, 0.0, Near).exists(d => c.excess(y + d * c.range.span, at) > 0) => s"${c.name} at its limit"
    }
    saturated.orElse(active)
