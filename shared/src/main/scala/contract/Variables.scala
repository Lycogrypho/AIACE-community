package it.grypho.scala.aiace
package contract

import upickle.default.ReadWriter

/** The role of a variable in the loop, ISA-style (AIACE DesignNotes Q3). */
enum VariableKind derives ReadWriter:
  /** Manipulated variable: written by the controller, read by the plant model. */
  case MV
  /** Process variable: measured by the plant model, read by the controller. */
  case PV
  /** Setpoint: set by the user, read by the controller. */
  case SP
  /** Disturbance: imposed on the plant model by a scenario. */
  case DV

/** A closed interval `[lo, hi]` of physical values.
 *
 *  @param lo the lowest value
 *  @param hi the highest value
 */
final case class ValueRange(lo: Double, hi: Double) derives ReadWriter:

  /** Whether `x` lies in the interval, bounds included.
   *
   *  @param x the value
   *  @return `lo <= x <= hi`
   */
  def contains(x: Double): Boolean = lo <= x && x <= hi

  /** The width `hi - lo`: the scale of the variable's noise (AIACE Q4) and of its weights (AIACE Q17). */
  def span: Double = hi - lo

/** What the loop and the UI know of a variable: never more, so a controller cannot see the plant model's
 *  internals (AIACE O4).
 *
 *  @param name    the variable's name, an identifier (it is also a name in the plant model's equations)
 *  @param kind    its role
 *  @param unit    the engineering unit shown to the user
 *  @param range   the physical range: values are clipped to it, and noise is scaled by it
 *  @param initial the value at the start of a run, inside the range
 *  @param rate    the rate limit in units per second, positive, on an MV only (AIACE Q11.10); an MV without one moves
 *                 unbounded - a PLC's rate 0 (AIACE F_0169, contract 2.0) - and a plant model always gives one
 *  @param deadBand  an MV's dead-band in units, 0 for none: a smaller move is dropped downstream, so a controller
 *                   does not propose one (AIACE F_0164) - knowledge, not enforcement
 *  @param learnBand where Learn may move an MV, inside its range; the range when absent (AIACE F_0164)
 */
final case class VariableDescriptor(name: String, kind: VariableKind, unit: String, range: ValueRange,
                                    initial: Double, rate: Option[Double], deadBand: Double = 0.0,
                                    learnBand: Option[ValueRange] = None) derives ReadWriter:

  /** Where Learn may move the variable: its Learn band, else its range. */
  def learnable: ValueRange = learnBand.getOrElse(range)

/** Checks of the descriptors a plant model declares. */
object VariableDescriptor:

  /** The descriptor itself if well formed, else its first problem.
   *
   *  @param d the descriptor
   *  @return `d`, or why it is refused
   */
  def check(d: VariableDescriptor): Either[DescriptorFailure, VariableDescriptor] =
    for
      _ <- checkName(d.name)
      _ <- checkRange(d.name, d.range)
      _ <- Either.cond(d.range.contains(d.initial), (), DescriptorFailure.InitialOutOfRange(d.name, d.initial, d.range))
      _ <- checkRate(d)
      _ <- checkBands(d)
    yield d

  private def checkBands(d: VariableDescriptor): Either[DescriptorFailure, Unit] =
    val mv = d.kind == VariableKind.MV
    for
      _ <- Either.cond(d.deadBand.isFinite && d.deadBand >= 0 && d.deadBand < d.range.span && (mv || d.deadBand == 0), (),
                       DescriptorFailure.InvalidDeadBand(d.name, d.deadBand))
      _ <- d.learnBand.fold(Right(()): Either[DescriptorFailure, Unit]) { b =>
             Either.cond(mv && b.lo < b.hi && d.range.contains(b.lo) && d.range.contains(b.hi), (),
                         DescriptorFailure.InvalidLearnBand(d.name, b))
           }
    yield ()

  private def checkRate(d: VariableDescriptor): Either[DescriptorFailure, Unit] =
    (d.kind, d.rate) match
      case (VariableKind.MV, Some(r)) if !(r > 0 && r.isFinite) => Left(DescriptorFailure.InvalidRate(d.name, r))
      case (VariableKind.MV, Some(_))                       => Right(())
      case (_, Some(_))                                     => Left(DescriptorFailure.UnexpectedRate(d.name))
      case (_, None)                                        => Right(())

/** Identifiers: a letter, then letters, digits or underscores - a name Leonardo's parser reads as one
 *  variable. A leading underscore is refused: Leonardo marks its internal kinds with one. */
private val Identifier = "[A-Za-z][A-Za-z0-9_]*".r

private def checkName(name: String): Either[DescriptorFailure, Unit] =
  Either.cond(Identifier.matches(name), (), DescriptorFailure.InvalidName(name))

private def checkRange(name: String, range: ValueRange): Either[DescriptorFailure, Unit] =
  Either.cond(range.lo < range.hi && range.lo.isFinite && range.hi.isFinite, (), DescriptorFailure.EmptyRange(name, range))

/** Why a variable or CV descriptor was refused. */
enum DescriptorFailure:
  /** The name is not an identifier. */
  case InvalidName(name: String)
  /** The range is empty, reversed or infinite. */
  case EmptyRange(name: String, range: ValueRange)
  /** The initial value lies outside the range. */
  case InitialOutOfRange(name: String, initial: Double, range: ValueRange)
  /** An MV whose rate limit is not a positive finite number: no rate limit is written as none (AIACE F_0169). */
  case InvalidRate(name: String, rate: Double)
  /** A rate limit on a variable that is not an MV. */
  case UnexpectedRate(name: String)
  /** A dead-band that is negative, not finite, not below the range's span, or on a variable that is not an MV (AIACE F_0164). */
  case InvalidDeadBand(name: String, deadBand: Double)
  /** A Learn band that is empty, outside the range, or on a variable that is not an MV (AIACE F_0164). */
  case InvalidLearnBand(name: String, band: ValueRange)
  /** A CV that combines no PV. */
  case NoTerms(name: String)

/** How a controller uses a CV (AIACE Q17). */
enum CvKind derives ReadWriter:
  /** Tracked to a setpoint. */
  case Setpoint
  /** Kept below a limit. */
  case UpperLimit
  /** Kept above a limit. */
  case LowerLimit
  /** Kept between two limits, by moving the MVs before it gets to either (AIACE decision E2, AIACE F_0162): a control objective,
   *  not two CVs. Its limits travel as the references `<name>.lower` and `<name>.upper` ([[CvDescriptor.references]]). */
  case Within

/** A controlled variable, declared by a controller as a linear combination of PVs (AIACE Q14 obs. 8), e.g.
 *  `dP = PT1 - PT2`.
 *
 *  @param name  the CV's name
 *  @param unit  its unit
 *  @param range its physical range
 *  @param kind  setpoint, one limit or two
 *  @param terms the coefficient of each PV it combines, by PV name
 */
final case class CvDescriptor(name: String, unit: String, range: ValueRange, kind: CvKind,
                              terms: Map[String, Double]) derives ReadWriter:

  /** The names its setpoint or limits travel under, wherever a setpoint travels by name - a cycle's setpoints, a
   *  default, a scenario, a recording, the page (AIACE F_0162): its own name, or a `within` CV's lower and upper limit, in
   *  that order. No variable's name has a dot, so none collides. */
  def references: Vector[String] =
    if kind == CvKind.Within then Vector(CvDescriptor.lowerOf(name), CvDescriptor.upperOf(name)) else Vector(name)

  /** The CV's bounds as its limits set them: infinite on a side it has no limit on, and on a side whose limit has no
   *  value.
   *
   *  @param at each reference's value, by name
   *  @return the lower and upper bound
   */
  def bounds(at: String => Option[Double]): (Double, Double) =
    val inf = Double.PositiveInfinity
    kind match
      case CvKind.Setpoint   => (-inf, inf)
      case CvKind.UpperLimit => (-inf, at(name).getOrElse(inf))
      case CvKind.LowerLimit => (at(name).getOrElse(-inf), inf)
      case CvKind.Within     => (at(CvDescriptor.lowerOf(name)).getOrElse(-inf), at(CvDescriptor.upperOf(name)).getOrElse(inf))

  /** How far a value is past the CV's limits: 0 within them, and always for a setpoint CV.
   *
   *  @param value the CV's value
   *  @param at    each reference's value, by name
   */
  def excess(value: Double, at: String => Option[Double]): Double =
    val (lo, hi) = bounds(at)
    math.max(0.0, lo - value) + math.max(0.0, value - hi)

  /** The CV's value from the PVs, or nothing when one of its PVs is missing.
   *
   *  @param pv the process variables of a cycle
   *  @return `sum of coefficient * PV`
   */
  def value(pv: Values): Option[Double] =
    terms.foldLeft(Option(0.0)) { case (acc, (n, c)) => acc.flatMap(s => pv.get(n).map(s + c * _)) }

/** Checks of the CVs a controller declares. */
object CvDescriptor:

  /** The name a `within` CV's lower limit travels under (AIACE F_0162).
   *
   *  @param cv the CV's name
   */
  def lowerOf(cv: String): String = s"$cv.lower"

  /** The name a `within` CV's upper limit travels under (AIACE F_0162).
   *
   *  @param cv the CV's name
   */
  def upperOf(cv: String): String = s"$cv.upper"

  /** Every reference the CVs take - a setpoint or limit by the CV's name, a band's two limits by theirs - with the
   *  range its value must lie in: the CV's (AIACE F_0162).
   *
   *  @param cvs the CVs
   */
  def referenceRanges(cvs: Vector[CvDescriptor]): Map[String, ValueRange] =
    cvs.flatMap(c => c.references.map(_ -> c.range)).toMap

  /** The descriptor itself if well formed, else its first problem.
   *
   *  @param d the descriptor
   *  @return `d`, or why it is refused
   */
  def check(d: CvDescriptor): Either[DescriptorFailure, CvDescriptor] =
    for
      _ <- checkName(d.name)
      _ <- checkRange(d.name, d.range)
      _ <- Either.cond(d.terms.nonEmpty, (), DescriptorFailure.NoTerms(d.name))
    yield d

/** The values of a set of variables at one cycle, by name (AIACE Q30: every outside reader - JSON, scenarios,
 *  the database, the UI - addresses a variable by name).
 *
 *  @param byName each variable's value
 */
final case class Values(byName: Map[String, Double]) derives ReadWriter:

  /** The value of a variable, if present.
   *
   *  @param name the variable
   *  @return its value
   */
  def get(name: String): Option[Double] = byName.get(name)

  /** These values with one set.
   *
   *  @param name  the variable
   *  @param value its value
   *  @return the new values
   */
  def updated(name: String, value: Double): Values = Values(byName.updated(name, value))

  /** The variables present. */
  def names: Set[String] = byName.keySet

/** Construction of [[Values]]. */
object Values:

  /** No values. */
  val empty: Values = Values(Map.empty)

  /** Values from pairs.
   *
   *  @param pairs name and value of each variable
   *  @return the values
   */
  def of(pairs: (String, Double)*): Values = Values(pairs.toMap)
