package it.grypho.scala.aiace
package controller
package configuration

import contract.*
import configuration.Json.*

/** A kind and the parameter values its file gives (AIACE F_0166): bound with them, the controller runs as the file says.
 *
 *  @param kind   the kind, on the configuration the file holds
 *  @param values the file's parameter values, completed with the kind's defaults
 */
final case class Configured(kind: ControllerKind, values: ParameterValues)

/** The configuration parameters (AIACE F_0166, decision (a)): per-member engineered parameters that say what a kind's
 *  configuration holds - a PID's structure, loops and learning point, say. They are read when a
 *  file becomes a configuration ([[Configure]]) and listed with the kind's parameters in `kinds.json`, never in a
 *  running controller's schema: the PID's other parameters depend on its structure (`kp_<loop>`, `vp_time_<valve>`),
 *  so the structure cannot change under a running controller. Each is optional: without it the configuration does not
 *  hold it - an MV rests where it starts, Learn excites around where the MVs are, a CV has no PID loop. Each kind's
 *  are its provider's ([[KindProvider.settings]], AIACE F_0201); the specs they are made of are here.
 */
object Settings:

  /** The widest value of a setting in an output's unit: the output's range is the PLC's, unknown to the file. */
  val Bound: Double = 1e12

  /** A number setting of an MV, in an output's unit.
   *
   *  @param name the setting
   *  @param mv   the MV it is of
   *  @param what its description
   */
  def value(name: String, mv: String, what: String): ParameterSpec =
    ParameterSpec(name, "", ParameterKind.Real(-Bound, Bound), ParameterValue.Real(0), what).per(ParameterScope.Mv(mv))

  /** A setting naming one of the outputs.
   *
   *  @param name  the setting
   *  @param scope the member it is of
   *  @param mvs   the outputs
   *  @param what  its description
   */
  def output(name: String, scope: ParameterScope, mvs: Vector[String], what: String): ParameterSpec =
    ParameterSpec(name, "", ParameterKind.Choice(mvs), ParameterValue.Choice(mvs.headOption.getOrElse("")), what).per(scope)

  /** An MV's learning point.
   *
   *  @param mv the MV
   */
  def learnPoint(mv: String): ParameterSpec =
    value(s"learn_point_$mv", mv, s"where Learn excites $mv around, in its unit, within its range; without it, where $mv is")

  /** A kind's configuration parameters on a configuration of `mvs` and `cvs`; none for a kind that has none or is not
   *  installed.
   *
   *  @param kind  the kind's id
   *  @param mvs   the outputs, by alias
   *  @param cvs   the CVs
   *  @param kinds the kinds installed
   */
  def of(kind: String, mvs: Vector[String], cvs: Vector[CvDescriptor],
         kinds: ControllerKinds = ControllerKinds.installed): Vector[ParameterSpec] =
    kinds.get(kind).fold(Vector.empty)(_.settings(mvs, cvs))

/** A file's entry made a kind (AIACE F_0166): the configuration the entry and the PLC's parameter set hold, and the
 *  parameter values the file gives, validated by the kind's schema. Refused whole, with every failure of a stage: the
 *  members first, then the kind, its structure and its parameters together. The kinds are the providers installed
 *  ([[ControllerKinds]], AIACE F_0201): this object names none.
 */
object Configure:

  /** The parameters an entry carries as fields of its own, never among `parameters`. */
  val Own: Set[String] = Set("ts", "hypothesis")

  private def invalid(at: String, why: String): Vector[ConfigurationFailure] = Vector(ConfigurationFailure.Invalid(at, why))

  private def repeated(at: String, names: Vector[String]): Vector[ConfigurationFailure] =
    names.diff(names.distinct).distinct.flatMap(n => invalid(at, s"$n named twice"))

  /** The kind's provider and the CVs' descriptors, or every failure of the kind's name and the members. */
  private def members(at: String, e: Entry, set: ParameterSet, kinds: ControllerKinds): Read[(KindProvider, Vector[CvDescriptor])] =
    val inputs   = e.inputs.map(_.alias)
    val outputs  = e.outputs.map(_.alias)
    val provider = kinds.get(e.kind)
    val failures =
      Option.when(provider.isEmpty)(ConfigurationFailure.UnknownKind(s"$at.kind", e.kind)).toVector ++
        repeated(s"$at.inputs", inputs) ++ repeated(s"$at.cvs", e.cvs.map(_.alias)) ++ repeated(s"$at.outputs", outputs) ++
        outputs.filter(inputs.contains).flatMap(n => invalid(s"$at.outputs", s"$n is an input too")) ++
        e.cvs.flatMap(cv => cv.terms.keys.toVector.sorted.filterNot(inputs.contains)
          .flatMap(n => invalid(s"$at.cvs.${cv.alias}.terms", s"$n is no input"))) ++
        e.cvs.filterNot(cv => set.ranges.contains(cv.alias)).flatMap(cv => invalid(s"$at.cvs.${cv.alias}", "no range in the parameter set"))
    val cvs = e.cvs.flatMap(cv => set.ranges.get(cv.alias).map(r => CvDescriptor(cv.alias, cv.unit, r, cv.kind, cv.terms)))
    provider.filter(_ => failures.isEmpty).map(_ -> cvs).toRight(failures)

  /** A file's value as the parameter's type, admitted by it, or why not. */
  private def typed(spec: ParameterSpec, v: ujson.Value): Either[ParameterFailure, ParameterValue] =
    ((spec.kind, v) match
      case (ParameterKind.Real(_, _), ujson.Num(x))                 => Right(ParameterValue.Real(x))
      case (ParameterKind.Integer(_, _), ujson.Num(x)) if x.isWhole => Right(ParameterValue.Integer(x.toLong))
      case (ParameterKind.Flag, ujson.Bool(b))                      => Right(ParameterValue.Flag(b))
      case (ParameterKind.Choice(_), ujson.Str(c))                  => Right(ParameterValue.Choice(c))
      case _                                                        => Left(ParameterFailure.WrongKind(spec.name, spec.kind.label)))
      .flatMap(spec.accept)

  /** The file's parameter values, the configuration's left out and the entry's `ts` put in, completed with the
   *  kind's defaults - or every failure. A learnt parameter is the controller's, never the file's. */
  private def values(at: String, e: Entry, kind: ControllerKind, consumed: Set[String]): Read[ParameterValues] =
    val schema = kind.parameters
    val rest   = e.parameters.toVector.sortBy(_._1).filterNot((n, _) => consumed(n))
    val read = all(rest.map { (n, v) =>
      val where = s"$at.parameters.$n"
      if Own(n) then Left(invalid(where, s"$n is the entry's own field"))
      else schema.specs.find(_.name == n) match
        case None                                                     => Left(Vector(ConfigurationFailure.Parameter(where, ParameterFailure.Unknown(n))))
        case Some(s) if s.parameterClass == ParameterClass.Learnt     => Left(invalid(where, "a learnt parameter is the controller's, never the file's"))
        case Some(s) => typed(s, v).map(n -> _).left.map(f => Vector(ConfigurationFailure.Parameter(where, f)))
    })
    val ts = schema.specs.find(_.name == "ts").map(s => s.accept(ParameterValue.Real(e.ts)).map("ts" -> _)
      .left.map(f => Vector(ConfigurationFailure.Parameter(s"$at.ts", f))))
    (read & all(ts.toVector)).flatMap((vs, t) =>
      schema.validate(ParameterValues((vs ++ t).toMap)).left.map(_.map(ConfigurationFailure.Parameter(s"$at.parameters", _))))

  /** The lookup of a configuration with no document to give: every name refused. */
  val NoDocuments: String => Either[String, String] = name => Left(s"no hypothesis $name to read")

  /** The entry's `hypothesis` read by `documents` and made the kind's own document by its provider (AIACE F_0173, AIACE F_0038):
   *  the kind carrying it, or every failure. A kind whose provider reads none refuses one, naming the kinds that do. */
  private def hypothesis(at: String, e: Entry, provider: KindProvider, kinds: ControllerKinds, kind: ControllerKind,
                         documents: String => Either[String, String]): (ControllerKind, Vector[ConfigurationFailure]) =
    (e.hypothesis, provider.hypothesis) match
      case (None, Some(h)) if h.required => (kind, invalid(s"$at.hypothesis", h.missing))
      case (None, _)                     => (kind, Vector.empty)
      case (Some(name), Some(h)) =>
        val names = h.names(at, e)
        documents(name).left.map(why => invalid(s"$at.hypothesis", why))
          .flatMap(text => h.read(at, e, kind, name, text))
          .fold(fs => (kind, fs ++ names), k => (k, names))
      case (Some(_), None) =>
        val carriers = kinds.all.flatMap(_.hypothesis.map(_.carries))
        val which =
          if carriers.isEmpty then "no kind does"
          else s"only ${carriers.mkString(" and ")} ${if carriers.size == 1 then "does" else "do"}"
        (kind, invalid(s"$at.hypothesis", s"${e.kind} carries no hypothesis: $which"))

  /** The kind an entry configures, on the CVs' ranges, setpoints and learning limits of the PLC's parameter set, and
   *  the values to bind it with - or every failure.
   *
   *  @param at         where the entry is in the file, e.g. `controllers[0]`
   *  @param e          the entry
   *  @param set        the PLC's parameter set, or the demo's in its stead
   *  @param documents  the text of the document an entry's `hypothesis` names - a template's, or a file's beside the
   *                    configuration - or why there is none: the controller reads no file (AIACE Q8)
   *  @param kinds      the kinds installed: an entry of any other is refused
   */
  def kind(at: String, e: Entry, set: ParameterSet, documents: String => Either[String, String] = NoDocuments,
           kinds: ControllerKinds = ControllerKinds.installed): Either[Vector[ConfigurationFailure], Configured] =
    members(at, e, set, kinds).flatMap { (provider, cvs) =>
      val (built, consumed, settings) = provider.build(EntryReader(at, e, cvs, set))
      val (kind, carried)             = hypothesis(at, e, provider, kinds, built, documents)
      val checks = settings ++ carried ++
        Option.when(e.kindVersion != kind.version)(ConfigurationFailure.KindVersion(s"$at.kindVersion", e.kind, e.kindVersion, kind.version)).toVector ++
        cvs.filterNot(cv => kind.cvKinds.contains(cv.kind)).flatMap(cv =>
          invalid(s"$at.cvs.${cv.name}.role", s"${e.kind} accepts no ${FileFormat.role(cv.kind)} CV"))
      (Either.cond(checks.isEmpty, (), checks) & values(at, e, kind, consumed)).map((_, v) => Configured(kind, v))
    }
