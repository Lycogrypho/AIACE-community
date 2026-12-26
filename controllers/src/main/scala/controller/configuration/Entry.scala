package it.grypho.scala.aiace
package controller
package configuration

import contract.*
import configuration.Json.*

/** An input of an entry: a PV the PLC sends.
 *
 *  @param alias its alias
 *  @param role  `measured` (or the reserved `disturbance`)
 *  @param unit  its unit
 */
final case class Input(alias: String, role: String, unit: String)

/** A CV of an entry, a combination of its inputs (AIACE decision A7).
 *
 *  @param alias its alias
 *  @param kind  its role's kind
 *  @param unit  its unit
 *  @param terms each input's coefficient
 */
final case class Cv(alias: String, kind: CvKind, unit: String, terms: Map[String, Double])

/** An output of an entry: an MV.
 *
 *  @param alias its alias
 *  @param unit  its unit
 */
final case class Output(alias: String, unit: String)

/** One controller of the file (AIACE DesignNotes 13.11). What only a deployment reads - the PLC, the checksum, the addresses - is
 *  optional here, so the demo's file, which has no PLC, has the same format less those (AIACE decision D14); a deployment's
 *  validation requires them.
 *
 *  @param identity    its identity, a UUID
 *  @param name        its name
 *  @param plc         the PLC it is linked to, by id
 *  @param kind        its kind's id
 *  @param kindVersion the kind's version it was written for
 *  @param ts          its sample time, seconds
 *  @param checksum    the checksum SIGMA computed over its canonical form
 *  @param inputs      its inputs, in order
 *  @param cvs         its CVs, in order
 *  @param outputs     its outputs, in order
 *  @param parameters  its parameters by name, as the file writes them
 *  @param hypothesis  design (c)'s hypothesis, if any: a template's name, or a file beside the configuration
 *  @param addresses   each reference's PLC address
 *  @param hypothesisNames the hypothesis's names bound to the entry's aliases, template name to alias (contract 1.1,
 *                         AIACE F_0173); a name not bound is the alias itself
 */
final case class Entry(identity: Option[String], name: String, plc: Option[String], kind: String, kindVersion: Int,
                       ts: Double, checksum: Option[Int], inputs: Vector[Input], cvs: Vector[Cv], outputs: Vector[Output],
                       parameters: Map[String, ujson.Value], hypothesis: Option[String], addresses: Map[String, String],
                       hypothesisNames: Map[String, String] = Map.empty)

/** Reading an entry. */
object Entry:

  private def input(at: String, v: ujson.Value): Read[Input] =
    obj(at, v).flatMap(o => (str(at, o, "alias") & str(at, o, "role") & str(at, o, "unit")).flatMap { case ((a, r), u) =>
      Either.cond(FileFormat.InputRoles.contains(r), Input(a, r, u),
                  Vector(ConfigurationFailure.Invalid(s"$at.role", s"$r is no input role: ${FileFormat.InputRoles.mkString(", ")}")))
    })

  private def cv(at: String, v: ujson.Value): Read[Cv] =
    obj(at, v).flatMap { o =>
      val role = str(at, o, "role").flatMap(r => FileFormat.CvRoles.collectFirst { case (`r`, k) => k }
        .toRight(Vector(ConfigurationFailure.Invalid(s"$at.role", s"$r is no CV role: ${FileFormat.CvRoles.map(_._1).mkString(", ")}"))))
      val terms = numbers(at, o, "terms").flatMap(t => Either.cond(t.nonEmpty, t, Vector(ConfigurationFailure.Invalid(s"$at.terms", "no term"))))
      (str(at, o, "alias") & role & str(at, o, "unit") & terms).map { case (((a, k), u), t) => Cv(a, k, u, t) }
    }

  private def output(at: String, v: ujson.Value): Read[Output] =
    obj(at, v).flatMap(o => (str(at, o, "alias") & str(at, o, "unit")).map(Output(_, _)))

  private def addresses(at: String, o: Map[String, ujson.Value]): Read[Map[String, String]] =
    o.get("addresses").fold[Read[Map[String, String]]](Right(Map.empty))(v => obj(s"$at.addresses", v).flatMap(m =>
      all(m.toVector.map((k, a) => a.strOpt.map(k -> _).toRight(Vector(ConfigurationFailure.Missing(s"$at.addresses.$k", "a text")))))
        .map(_.toMap)))

  private def names(at: String, o: Map[String, ujson.Value]): Read[Map[String, String]] =
    o.get("hypothesisNames").fold[Read[Map[String, String]]](Right(Map.empty))(v => obj(s"$at.hypothesisNames", v).flatMap(m =>
      all(m.toVector.sortBy(_._1).map((k, a) => a.strOpt.filter(_.nonEmpty).map(k -> _)
        .toRight(Vector(ConfigurationFailure.Missing(s"$at.hypothesisNames.$k", "an alias"))))).map(_.toMap)))
      .flatMap(m => Either.cond(m.isEmpty || o.contains("hypothesis"), m,
                                Vector(ConfigurationFailure.Invalid(s"$at.hypothesisNames", "names bound without a hypothesis"))))

  /** The keys an entry may carry (the contract's schema admits no other). */
  val Keys: Set[String] = Set("identity", "name", "plc", "kind", "kindVersion", "ts", "checksum", "inputs", "cvs", "outputs",
                              "parameters", "hypothesis", "hypothesisNames", "addresses")

  /** An entry of the file, or every failure found in it.
   *
   *  @param at where it is in the file, e.g. `controllers[0]`
   *  @param v  the entry
   */
  def read(at: String, v: ujson.Value): Either[Vector[ConfigurationFailure], Entry] =
    obj(at, v).flatMap { o =>
      val unknown = o.keys.toVector.sorted.filterNot(Keys).map(k => ConfigurationFailure.Invalid(s"$at.$k", "no such key"))
      val checksum   = o.get("checksum").fold[Read[Option[Int]]](Right(None))(_ => whole(at, o, "checksum").map(Some(_)))
      val parameters = o.get("parameters").fold[Read[Map[String, ujson.Value]]](Right(Map.empty))(obj(s"$at.parameters", _))
      val ts         = number(at, o, "ts").flatMap(t => Either.cond(t > 0, t, Vector(ConfigurationFailure.Invalid(s"$at.ts", "not above 0"))))
      (optStr(at, o, "identity") & str(at, o, "name") & optStr(at, o, "plc") & str(at, o, "kind") & whole(at, o, "kindVersion") &
        ts & checksum & list(at, o, "inputs")(input) & list(at, o, "cvs")(cv) & list(at, o, "outputs")(output) & parameters &
        optStr(at, o, "hypothesis") & addresses(at, o) & names(at, o)).map {
        case (((((((((((((identity, name), plc), kind), version), t), sum), inputs), cvs), outputs), params), hypothesis), addrs),
              bound) =>
          Entry(identity, name, plc, kind, version, t, sum, inputs, cvs, outputs, params, hypothesis, addrs, bound)
      }.left.map(unknown ++ _).flatMap(e => Either.cond(unknown.isEmpty, e, unknown))
    }

/** What the PLC's parameter set gives a controller (AIACE DesignNotes 13.11): each CV's range and learning limit(s), and the
 *  setpoints it starts from - the demo's file carries one in its stead.
 *
 *  @param ranges      each CV's range, by alias
 *  @param setpoints   each setpoint or limit to start from, by reference (a `within` CV's two)
 *  @param learnLimits each limit CV's learning limit, by reference
 */
final case class ParameterSet(ranges: Map[String, ValueRange], setpoints: Map[String, Double] = Map.empty,
                              learnLimits: Map[String, Double] = Map.empty)

/** Reading a parameter set. */
object ParameterSet:

  private def range(at: String, v: ujson.Value): Read[ValueRange] =
    v.arrOpt.map(_.toVector.flatMap(_.numOpt)) match
      case Some(Vector(lo, hi)) if lo.isFinite && hi.isFinite && lo < hi => Right(ValueRange(lo, hi))
      case _ => fail(at, "[low, high], low below high")

  /** A parameter set as the demo's file writes it - `{"ranges": {"FT2": [0, 2]}, "setpoints": {...},
   *  "learnLimits": {...}}` - or every failure found.
   *
   *  @param at where it is in the file
   *  @param v  the set
   */
  def read(at: String, v: ujson.Value): Either[Vector[ConfigurationFailure], ParameterSet] =
    obj(at, v).flatMap { o =>
      val ranges = field(at, o, "ranges").flatMap(obj(s"$at.ranges", _)).flatMap(m =>
        all(m.toVector.map((n, r) => range(s"$at.ranges.$n", r).map(n -> _))).map(_.toMap))
      (ranges & numbers(at, o, "setpoints", optional = true) & numbers(at, o, "learnLimits", optional = true))
        .map { case ((r, s), l) => ParameterSet(r, s, l) }
    }
