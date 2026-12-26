package it.grypho.scala.aiace
package contract

import upickle.default.ReadWriter

/** The type and admissible values of a parameter: what the UI builds its form from (AIACE Q3). */
enum ParameterKind derives ReadWriter:
  /** A real number in `[min, max]`. */
  case Real(min: Double, max: Double)
  /** An integer in `[min, max]`. */
  case Integer(min: Long, max: Long)
  /** A yes / no switch. */
  case Flag
  /** One of a fixed list of names. */
  case Choice(options: Vector[String])

  /** The kind's name, as a failure reports it. */
  def label: String = this match
    case Real(_, _)    => "Real"
    case Integer(_, _) => "Integer"
    case Flag          => "Flag"
    case Choice(_)     => "Choice"

/** A parameter's value, of one of the four kinds. */
enum ParameterValue derives ReadWriter:
  /** A real number. */
  case Real(value: Double)
  /** An integer. */
  case Integer(value: Long)
  /** A switch. */
  case Flag(value: Boolean)
  /** A choice, by name. */
  case Choice(value: String)

/** Who sets a parameter of a controller (AIACE ACA-15, AIACE DesignNotes 13.5 D12, AIACE F_0165). */
enum ParameterClass derives ReadWriter:
  /** Set by the configuration alone - in a deployment the PLC's file; an edit elsewhere would be overwritten. */
  case Engineered
  /** Started from the configuration, then changed by autotuning or an engineer, and kept with what the controller
   *  learnt, so reloading the configuration never undoes a tuning. */
  case Tuned
  /** Set by the controller from data alone. Reserved: no parameter is learnt yet - the model is state, not a
   *  parameter. */
  case Learnt

  /** The class as the kinds' document writes it: `engineered`, `tuned`, `learnt`. */
  def label: String = toString.toLowerCase

/** Which member a parameter belongs to (AIACE ACA-15, AIACE F_0165): the kind as a whole, or one CV or one MV of its
 *  configuration. A member's parameter is named `<base>_<member>`, e.g. `w_FT2`. */
enum ParameterScope derives ReadWriter:
  /** The kind as a whole. */
  case Kind
  /** One CV, by name. */
  case Cv(member: String)
  /** One MV, by name. */
  case Mv(member: String)

/** One parameter of a plant model, a controller or the simulation.
 *
 *  @param name           the parameter's name, unique in its schema
 *  @param unit           its unit, empty when dimensionless
 *  @param kind           its type and admissible values
 *  @param default        the value used when none is given, admissible by `kind`
 *  @param description    one line for the UI
 *  @param parameterClass who sets it (AIACE F_0165); engineered unless a controller says otherwise
 *  @param scope          the member it belongs to (AIACE F_0165); the kind unless a controller says otherwise
 */
final case class ParameterSpec(name: String, unit: String, kind: ParameterKind, default: ParameterValue,
                               description: String, parameterClass: ParameterClass = ParameterClass.Engineered,
                               scope: ParameterScope = ParameterScope.Kind) derives ReadWriter:

  /** This parameter, tuned. */
  def tuned: ParameterSpec = copy(parameterClass = ParameterClass.Tuned)

  /** This parameter, belonging to a member.
   *
   *  @param member the member's scope
   */
  def per(member: ParameterScope): ParameterSpec = copy(scope = member)

  /** The name with its member written as a placeholder - `w_<cv>`, `r_<mv>` - as the kinds' document lists it; the
   *  name itself for the kind's own parameters. */
  def template: String = scope match
    case ParameterScope.Kind      => name
    case ParameterScope.Cv(member) => name.stripSuffix(member) + "<cv>"
    case ParameterScope.Mv(member) => name.stripSuffix(member) + "<mv>"

  /** `value` if this parameter admits it, else why not.
   *
   *  @param value the candidate
   *  @return `value`, or the failure
   */
  def accept(value: ParameterValue): Either[ParameterFailure, ParameterValue] =
    (kind, value) match
      case (ParameterKind.Real(lo, hi), ParameterValue.Real(x)) =>
        Either.cond(x.isFinite && lo <= x && x <= hi, value, ParameterFailure.OutOfRange(name, x, lo, hi))
      case (ParameterKind.Integer(lo, hi), ParameterValue.Integer(n)) =>
        Either.cond(lo <= n && n <= hi, value, ParameterFailure.OutOfRange(name, n.toDouble, lo.toDouble, hi.toDouble))
      case (ParameterKind.Flag, ParameterValue.Flag(_)) => Right(value)
      case (ParameterKind.Choice(options), ParameterValue.Choice(c)) =>
        Either.cond(options.contains(c), value, ParameterFailure.NotAnOption(name, c, options))
      case _ => Left(ParameterFailure.WrongKind(name, kind.label))

/** Parameter values by name.
 *
 *  @param byName each parameter's value
 */
final case class ParameterValues(byName: Map[String, ParameterValue]) derives ReadWriter:

  /** A real parameter's value, if present and real.
   *
   *  @param name the parameter
   *  @return its value
   */
  def real(name: String): Option[Double] = byName.get(name).collect { case ParameterValue.Real(x) => x }

  /** An integer parameter's value, if present and integer.
   *
   *  @param name the parameter
   *  @return its value
   */
  def integer(name: String): Option[Long] = byName.get(name).collect { case ParameterValue.Integer(n) => n }

  /** A switch's value, if present and a switch.
   *
   *  @param name the parameter
   *  @return its value
   */
  def flag(name: String): Option[Boolean] = byName.get(name).collect { case ParameterValue.Flag(b) => b }

  /** A choice's value, if present and a choice.
   *
   *  @param name the parameter
   *  @return the option chosen
   */
  def choice(name: String): Option[String] = byName.get(name).collect { case ParameterValue.Choice(c) => c }

/** Construction of [[ParameterValues]]. */
object ParameterValues:

  /** No values: every parameter at its default once validated. */
  val empty: ParameterValues = ParameterValues(Map.empty)

/** Why a parameter value, or a schema, was refused. */
enum ParameterFailure:
  /** No parameter of that name exists. */
  case Unknown(name: String)
  /** The value is of another kind than the parameter's. */
  case WrongKind(name: String, expected: String)
  /** The number lies outside `[min, max]`, or is not finite. */
  case OutOfRange(name: String, value: Double, min: Double, max: Double)
  /** The choice is not one of the options. */
  case NotAnOption(name: String, value: String, options: Vector[String])
  /** Two parameters of a schema share a name. */
  case Duplicate(name: String)
  /** A parameter's default is not admissible by its own kind. */
  case InvalidDefault(name: String)

/** The parameters of a plant model, a controller or the simulation: the UI builds a form from it, and
 *  every value set from outside is validated against it.
 *
 *  @param specs the parameters, in display order
 */
final case class ParameterSchema(specs: Vector[ParameterSpec]) derives ReadWriter:

  /** Every parameter at its default. */
  def defaults: ParameterValues = ParameterValues(specs.map(s => s.name -> s.default).toMap)

  /** `values` completed with the defaults, or **every** failure found (AIACE Q30: a form shows all its
   *  problems at once).
   *
   *  @param values the values given, possibly partial
   *  @return all parameters' values, or the failures, never empty
   */
  def validate(values: ParameterValues): Either[Vector[ParameterFailure], ParameterValues] =
    val known   = specs.map(_.name).toSet
    val unknown = values.byName.keys.toVector.sorted.filterNot(known).map(ParameterFailure.Unknown(_))
    val checked = specs.map(s => values.byName.get(s.name).fold(Right(s.default))(s.accept).map(s.name -> _))
    val failures = unknown ++ checked.collect { case Left(f) => f }
    if failures.isEmpty then Right(ParameterValues(checked.collect { case Right(p) => p }.toMap))
    else Left(failures)

  /** `values` made complete and valid for a controller to run on (AIACE F_0232): each value the schema accepts is kept, each
   *  missing or refused one is at its default - one bad value resets no other -, an unknown name is dropped.
   *
   *  @param values the values given, possibly partial or invalid
   *  @return every parameter's value, and the names whose given value was refused
   */
  def completed(values: ParameterValues): (ParameterValues, Vector[String]) =
    val read = specs.map(s => (s.name, values.byName.get(s.name).map(s.accept), s.default))
    (ParameterValues(read.map((n, r, d) => n -> r.flatMap(_.toOption).getOrElse(d)).toMap),
     read.collect { case (n, Some(Left(_)), _) => n })

/** Construction of [[ParameterSchema]]. */
object ParameterSchema:

  /** A schema with no parameters. */
  val empty: ParameterSchema = ParameterSchema(Vector.empty)

  /** A schema if its names are unique and its defaults admissible, else every problem.
   *
   *  @param specs the parameters
   *  @return the schema, or the failures
   */
  def checked(specs: Vector[ParameterSpec]): Either[Vector[ParameterFailure], ParameterSchema] =
    val names    = specs.map(_.name)
    val repeated = names.diff(names.distinct).distinct.map(ParameterFailure.Duplicate(_))
    val badDefaults = specs.filter(s => s.accept(s.default).isLeft).map(s => ParameterFailure.InvalidDefault(s.name))
    val failures = repeated ++ badDefaults
    Either.cond(failures.isEmpty, ParameterSchema(specs), failures)
