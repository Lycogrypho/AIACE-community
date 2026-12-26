package it.grypho.scala.aiace
package controller
package configuration

import contract.*
import expression.Expressions

/** The configuration file's format (AIACE DesignNotes 13.11): the `CM_AC` contract's version, the alias rule and the roles.
 *  One definition, which the contract's released files state.
 */
object FileFormat:

  /** The contract's version, `MAJOR.MINOR`. 2.4 (AIACE F_0234): `kinds.json` states each kind's structural rules - no key
   *  of the file changed; 2.3 (AIACE F_0208): `event.code` 20, performance degraded - no key of the file
   *  changed; 2.2 (AIACE F_0169): a Modbus PLC entry's `unitId` and `wordOrder`, an
   *  OPC UA entry's `security.user`; 2.1: the contract spells an address - a NodeId's text without the
   *  namespace index, or a Modbus `<register>:<address>`; 2.0 (AIACE F_0193): a range is addressed as two values, `<path>.lo`
   *  and `<path>.hi`, and a rate of 0 means none - a key replaced, so a major; 1.1 added an entry's `hypothesisNames`
   *  (AIACE F_0173). */
  val Version: String = "2.4"

  /** The major a file must carry to be read: a minor only adds. */
  val Major: Int = parse(Version).fold(0)(_._1)

  /** The newest minor read: a file of an older one reads, a newer one may carry what this application ignores. */
  val Minor: Int = parse(Version).fold(0)(_._2)

  private def parse(version: String): Option[(Int, Int)] = version.split('.') match
    case Array(m, n) => m.toIntOption.zip(n.toIntOption)
    case _           => None

  /** Whether a file of `version` is read: its major, at an equal or older minor (the schema's rule).
   *
   *  @param version the file's `contract`
   */
  def reads(version: String): Boolean = parse(version).exists((m, n) => m == Major && n <= Minor)

  /** An alias's pattern - `VariableDescriptor`'s rule. */
  val AliasPattern: String = "^[A-Za-z][A-Za-z0-9_]*$"

  /** Whether `alias` is one the contract admits: [[AliasPattern]], and a name Leonardo reads as one variable.
   *
   *  @param alias the alias
   */
  def admits(alias: String): Boolean = alias.matches(AliasPattern) && Expressions.isVariable(alias)

  /** An input's roles; `disturbance` is reserved - no kind accepts it yet. */
  val InputRoles: Vector[String] = Vector("measured", "disturbance")

  /** A CV's roles, as the file writes them, with the kind each is. */
  val CvRoles: Vector[(String, CvKind)] =
    Vector("setpoint" -> CvKind.Setpoint, "upper" -> CvKind.UpperLimit, "lower" -> CvKind.LowerLimit, "within" -> CvKind.Within)

  /** A CV kind's role, as the file writes it.
   *
   *  @param k the CV's kind
   */
  def role(k: CvKind): String = CvRoles.collectFirst { case (r, kind) if kind == k => r }.getOrElse(k.toString)

  /** The major of a `MAJOR.MINOR` version, if it is one.
   *
   *  @param version the version
   */
  def major(version: String): Option[Int] = parse(version).map(_._1)

/** Why a file, or a part of it, configures no controller. Each names where in the file it was found. */
enum ConfigurationFailure:
  /** A file of a contract version this application does not read - another major, or a newer minor: nothing else in
   *  it is read. */
  case Version(read: String)
  /** A key the format requires is absent, or of the wrong type. */
  case Missing(at: String, expected: String)
  /** A value the format refuses. */
  case Invalid(at: String, why: String)
  /** A kind the application does not offer. */
  case UnknownKind(at: String, kind: String)
  /** A kind's version the application does not read. */
  case KindVersion(at: String, kind: String, read: Int, offered: Int)
  /** A parameter the kind refuses. */
  case Parameter(at: String, failure: ParameterFailure)
  /** A structure the kind cannot run, e.g. an MV driven by two PID loops. */
  case Structure(at: String, why: String)

  /** The failure in words, with where it was found. */
  def message: String = this match
    case Version(read)                         => s"contract: $read, this application reads ${FileFormat.Major}.0 to ${FileFormat.Version}"
    case Missing(at, expected)                 => s"$at: $expected expected"
    case Invalid(at, why)                      => s"$at: $why"
    case UnknownKind(at, kind)                 => s"$at: no kind $kind"
    case KindVersion(at, kind, read, offered)  => s"$at: $kind version $read, this application reads $offered"
    case Parameter(at, f)                      => s"$at: $f"
    case Structure(at, why)                    => s"$at: $why"

/** The readers of the file's JSON: each answers every failure it finds, never the first alone. */
private[configuration] object Json:

  /** A value read, or every failure found. */
  type Read[A] = Either[Vector[ConfigurationFailure], A]

  extension [A](a: Read[A])
    /** Both values, or the failures of both. */
    def &[B](b: Read[B]): Read[(A, B)] = (a, b) match
      case (Right(x), Right(y)) => Right((x, y))
      case _                    => Left(a.left.getOrElse(Vector.empty) ++ b.left.getOrElse(Vector.empty))

  /** Every value, or every failure among them. */
  def all[A](reads: Vector[Read[A]]): Read[Vector[A]] =
    val failures = reads.flatMap(_.left.getOrElse(Vector.empty))
    Either.cond(failures.isEmpty, reads.collect { case Right(x) => x }, failures)

  def fail(at: String, expected: String): Read[Nothing] = Left(Vector(ConfigurationFailure.Missing(at, expected)))

  def obj(at: String, v: ujson.Value): Read[Map[String, ujson.Value]] =
    v.objOpt.map(_.toMap).toRight(Vector(ConfigurationFailure.Missing(at, "an object")))

  def field(at: String, o: Map[String, ujson.Value], key: String): Read[ujson.Value] =
    o.get(key).toRight(Vector(ConfigurationFailure.Missing(s"$at.$key", "a value")))

  def str(at: String, o: Map[String, ujson.Value], key: String): Read[String] =
    field(at, o, key).flatMap(_.strOpt.filter(_.nonEmpty).toRight(Vector(ConfigurationFailure.Missing(s"$at.$key", "a text"))))

  def optStr(at: String, o: Map[String, ujson.Value], key: String): Read[Option[String]] =
    o.get(key).fold[Read[Option[String]]](Right(None))(_ => str(at, o, key).map(Some(_)))

  def num(at: String, v: ujson.Value): Read[Double] =
    v.numOpt.filter(_.isFinite).toRight(Vector(ConfigurationFailure.Missing(at, "a finite number")))

  def number(at: String, o: Map[String, ujson.Value], key: String): Read[Double] = field(at, o, key).flatMap(num(s"$at.$key", _))

  def whole(at: String, o: Map[String, ujson.Value], key: String): Read[Int] =
    number(at, o, key).flatMap(x => Either.cond(x.isWhole && x.abs <= Int.MaxValue, x.toInt,
                                                   Vector(ConfigurationFailure.Missing(s"$at.$key", "a whole number"))))

  /** A list's elements, each read with its index in its place, every element's failures together. */
  def list[A](at: String, o: Map[String, ujson.Value], key: String)(each: (String, ujson.Value) => Read[A]): Read[Vector[A]] =
    field(at, o, key).flatMap(_.arrOpt.toRight(Vector(ConfigurationFailure.Missing(s"$at.$key", "a list"))))
      .flatMap(xs => all(xs.toVector.zipWithIndex.map((x, i) => each(s"$at.$key[$i]", x))))

  /** An object of numbers by name, absent read as empty when `optional`. */
  def numbers(at: String, o: Map[String, ujson.Value], key: String, optional: Boolean = false): Read[Map[String, Double]] =
    o.get(key) match
      case None if optional => Right(Map.empty)
      case _ =>
        field(at, o, key).flatMap(obj(s"$at.$key", _)).flatMap(m =>
          all(m.toVector.map((n, v) => num(s"$at.$key.$n", v).map(n -> _))).map(_.toMap))
