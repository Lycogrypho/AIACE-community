package it.grypho.scala.aiace
package plantmodel

import contract.*
import expression.Expressions
import it.grypho.scala.leonardo.core.{Environment, _Expression}
import it.grypho.scala.leonardo.equation.{CompareOp, _Comparison}
import it.grypho.scala.leonardo.optimize.nsolve

import scala.util.Try

import LoadFailure.*

/** An alarm, compiled: two sides and the relation between them.
 *
 *  @param name    the alarm
 *  @param lhs     the left side over the model's vector
 *  @param op      the relation
 *  @param rhs     the right side
 *  @param latch   whether it stays raised
 *  @param effects each effect as the parameter's index and its new value
 */
private[plantmodel] final case class CompiledAlarm(name: String, lhs: Array[Double] => Double, op: CompareOp,
                                                   rhs: Array[Double] => Double, latch: Boolean,
                                                   effects: Vector[(Int, Double)]):
  /** Whether the condition holds at `x`. */
  def holds(x: Array[Double]): Boolean =
    val (l, r) = (lhs(x), rhs(x))
    op match
      case CompareOp.Lt => l < r
      case CompareOp.Gt => l > r
      case CompareOp.Le => l <= r
      case CompareOp.Ge => l >= r
      case CompareOp.Ne => l != r

/** The equations of a loaded model, compiled once over one positional vector
 *  `(states, mvs, parameters, unknowns, algebra)`.
 *
 *  The algebra entries are evaluated in order into their own slots, so an entry, a derivative or a PV
 *  reads an earlier entry as a variable and no expression is substituted into another. The parameters are
 *  in the vector too, so an alarm's effect - or a parameter changed during a run - needs no recompilation.
 *  The unknowns are solved first at every evaluation, with Leonardo's `nsolve` over the compiled
 *  residuals, each residual's terms compiled apart so the root is certified against their size.
 */
private[plantmodel] final class Equations(val states: Vector[String], val mvs: Vector[String],
                                          val parameters: Vector[String], val unknowns: Vector[String],
                                          val algebraNames: Vector[String],
                                          algebra: Vector[Array[Double] => Double],
                                          residuals: Vector[Vector[Array[Double] => Double]],
                                          derivatives: Vector[Array[Double] => Double],
                                          val pvs: Vector[(String, Array[Double] => Double)],
                                          val alarms: Vector[CompiledAlarm]):

  private val (s, m, p, n) = (states.size, mvs.size, parameters.size, unknowns.size)

  /** The whole vector at a state and given unknowns, the algebra computed. */
  private def filled(y: Array[Double], u: Array[Double], q: Array[Double], z: Array[Double]): Array[Double] =
    val x = Array.ofDim[Double](s + m + p + n + algebra.size)
    System.arraycopy(y, 0, x, 0, s)
    System.arraycopy(u, 0, x, s, m)
    System.arraycopy(q, 0, x, s + m, p)
    System.arraycopy(z, 0, x, s + m + p, n)
    algebra.indices.foreach(k => x(s + m + p + n + k) = algebra(k)(x))
    x

  private def residual(x: Array[Double]): Array[Double] = residuals.map(_.foldLeft(0.0)((acc, t) => acc + t(x))).toArray

  /** The whole vector at a state: the unknowns solved, then the algebra computed.
   *
   *  @param y     the states
   *  @param u     the MVs
   *  @param q     the parameters
   *  @param guess the unknowns' starting point, the last solution for a warm start
   *  @return the vector, or why the unknowns have no certified root
   */
  def vector(y: Array[Double], u: Array[Double], q: Array[Double], guess: Array[Double]): Either[String, Array[Double]] =
    if n == 0 then Right(filled(y, u, q, guess))
    else
      def f(z: Array[Double]) = residual(filled(y, u, q, z))
      // Central differences: the residuals' kinks (`abs`, `maximum`) have no symbolic derivative to trust.
      def jacobianAt(z: Array[Double]): Array[Double] =
        val j = Array.ofDim[Double](n * n)
        (0 until n).foreach { c =>
          val h          = Equations.Step * math.max(1.0, math.abs(z(c)))
          val (up, down) = (z.clone, z.clone)
          up(c) += h
          down(c) -= h
          val (fu, fd) = (f(up), f(down))
          (0 until n).foreach(r => j(r * n + c) = (fu(r) - fd(r)) / (2 * h))
        }
        j
      // The solve asks the scale at the point whose Jacobian it has just taken: 2n evaluations saved each time.
      val jacobian = Equations.AtLastPoint(jacobianAt)
      // What the certificate measures a residual against: its terms as written, and to first order the terms an
      // expansion in the unknowns would give, |dF/dz| |z| - so a residual whose written terms all vanish at its
      // root (no flow through a shut valve: Q_m - Q_v2 with both near zero) is still measured against the
      // pressures that balance there, not against rounding.
      def scale(z: Array[Double]) =
        val (x, j) = (filled(y, u, q, z), jacobian(z))
        residuals.indices.map { r =>
          residuals(r).foldLeft(0.0)((acc, t) => acc + math.abs(t(x))) +
            (0 until n).foldLeft(0.0)((acc, c) => acc + math.abs(j(r * n + c)) * math.max(math.abs(z(c)), Equations.Floor))
        }.toArray
      // The solver's first step is at most 100 times the size of its start: from a tiny one - the pressures of a stopped
      // pump decay towards 0 and never reach it - it can no longer see a gain, and reports no root.
      val from     = guess.toVector.map(z => if z == 0.0 || math.abs(z) >= Equations.Floor then z else math.signum(z) * Equations.Floor)
      val (lo, hi) = (Vector.fill(n)(Double.NegativeInfinity), Vector.fill(n)(Double.PositiveInfinity))
      nsolve(f, jacobian, scale, from, lo, hi, Equations.Env)
        .left.map(why => s"the unknowns ${unknowns.mkString(", ")} have no root: $why")
        .map(r => filled(y, u, q, r.x.toArray))

  /** The unknowns' values in a vector [[vector]] made. */
  def unknownsOf(x: Array[Double]): Array[Double] = x.slice(s + m + p, s + m + p + n)

  /** The states' time derivatives, and the unknowns solved on the way. */
  def derivative(y: Array[Double], u: Array[Double], q: Array[Double],
                 guess: Array[Double]): Either[String, (Array[Double], Array[Double])] =
    vector(y, u, q, guess).map(x => (derivatives.map(_(x)).toArray, unknownsOf(x)))

  /** One cycle of classical Runge-Kutta, the MVs and the parameters held (zero-order hold); each evaluation's
   *  solve warm-started from the one before.
   *
   *  @param y0       the states at the start
   *  @param z0       the unknowns' last solution
   *  @param dt       the cycle, in seconds
   *  @param substeps steps per cycle
   *  @return the states at the end and the unknowns' last solution, or why the unknowns have no root
   */
  def rk4(y0: Array[Double], u: Array[Double], q: Array[Double], z0: Array[Double], dt: Double,
          substeps: Int): Either[String, (Array[Double], Array[Double])] =
    val h = dt / substeps
    def ahead(y: Array[Double], k: Array[Double], f: Double) = y.indices.map(i => y(i) + f * k(i)).toArray
    (0 until substeps).foldLeft(Right((y0, z0)): Either[String, (Array[Double], Array[Double])]) { (acc, _) =>
      acc.flatMap { (y, z) =>
        for
          (k1, z1) <- derivative(y, u, q, z)
          (k2, z2) <- derivative(ahead(y, k1, h / 2), u, q, z1)
          (k3, z3) <- derivative(ahead(y, k2, h / 2), u, q, z2)
          (k4, z4) <- derivative(ahead(y, k3, h), u, q, z3)
        yield (y.indices.map(i => y(i) + h / 6 * (k1(i) + 2 * k2(i) + 2 * k3(i) + k4(i))).toArray, z4)
      }
    }

/** What every model's solve shares. */
private[plantmodel] object Equations:

  /** Bindings and precision of the solve: none bound, Leonardo's default precision. */
  val Env: Environment = Environment()

  /** The central difference's relative step. */
  val Step: Double = 1e-7

  /** The least size of an unknown in a residual's scale, in the unknown's unit: an unknown at zero - every
   *  pressure gone with the pump stopped - still gives its residual a size to be certified against. Also the least size
   *  a solve starts an unknown from, unless it is exactly 0. */
  val Floor: Double = 1e-9

  /** A function of a point that remembers its value at the last point asked, so asking there again computes nothing:
   *  one solve's, never shared between threads. Each answer is a copy, so a caller writing into it changes nothing
   *  kept.
   *
   *  @param f the function
   */
  final class AtLastPoint(f: Array[Double] => Array[Double]) extends (Array[Double] => Array[Double]):
    private var last: Option[(Array[Double], Array[Double])] = None

    def apply(z: Array[Double]): Array[Double] =
      val value = last.collect { case (at, v) if java.util.Arrays.equals(at, z) => v }.getOrElse {
        val v = f(z)
        last = Some((z.clone, v))
        v
      }
      value.clone

/** The equation-defined plant model kind: a JSON document whose equations are Leonardo
 *  expressions, checked as a whole when loaded. Made by [[EquationKind.load]] only.
 *
 *  @param id          the document's identifier
 *  @param name        its display name
 *  @param parameters  its parameters
 *  @param mvs         its MVs
 *  @param pvs         its PVs, each `initial` computed from the initial state
 *  @param phases      its phases
 *  @param diagram     its P&ID image
 */
final class EquationKind private (val id: String, val name: String, val parameters: ParameterSchema,
                                  val mvs: Vector[VariableDescriptor], val pvs: Vector[VariableDescriptor],
                                  val phases: Vector[PhaseDescriptor], val diagram: Option[String],
                                  private[plantmodel] val equations: Equations,
                                  private[plantmodel] val initialStates: Vector[Double],
                                  private[plantmodel] val initialUnknowns: Vector[Double],
                                  private[plantmodel] val substeps: Int,
                                  private[plantmodel] val maxStep: Option[Double])
  extends PlantModelKind:

  /** The steps of a cycle of `dt` seconds: the document's substeps, or more when they would be longer than its
   *  `maxStep`; none when that is more than [[EquationKind.MaxSteps]].
   *
   *  @param dt the cycle, in seconds
   *  @return the steps, or none
   */
  private[plantmodel] def steps(dt: Double): Option[Int] =
    val needed = maxStep.fold(1.0)(h => math.ceil(dt / h))
    Option.when(needed <= EquationKind.MaxSteps)(math.max(substeps, needed.toInt))

  private def parameterVector(values: ParameterValues): Vector[Double] =
    equations.parameters.map(n => values.real(n).getOrElse(Double.NaN))

  def instantiate(config: ParameterValues): Either[PlantModelFailure, PlantModel] =
    parameters.validate(config).left.map(PlantModelFailure.Parameters(_))
      .map(v => EquationModel(this, initialStates, parameterVector(v), Set.empty, initialUnknowns))

  def restore(snapshot: ujson.Value, config: ParameterValues): Either[RestoreFailure, PlantModel] =
    def field(name: String) = snapshot.objOpt.flatMap(_.get(name))
    for
      format <- field("format").flatMap(_.numOpt).toRight(RestoreFailure.Invalid("no format"))
      _      <- Either.cond(format == EquationModel.SnapshotFormat, (), RestoreFailure.UnknownFormat(format.toString))
      states <- field("states").flatMap(_.objOpt).toRight(RestoreFailure.Invalid("no states"))
      y      <- traverse(equations.states)(n => states.get(n).flatMap(_.numOpt).filter(_.isFinite)
                  .toRight(RestoreFailure.Invalid(s"state $n missing or not a finite number")))
      names  <- field("latched").flatMap(_.arrOpt).toRight(RestoreFailure.Invalid("no latched alarms"))
      latched <- traverse(names.toVector)(v => v.strOpt.filter(n => equations.alarms.exists(a => a.latch && a.name == n))
                   .toRight(RestoreFailure.Invalid(s"$v is no latching alarm")))
      // The unknowns' last solution is only a warm start: a snapshot without it (or without one) starts from the
      // values solved at the kind's initial state.
      solved  = field("unknowns").flatMap(_.objOpt)
      z      <- traverse(equations.unknowns.zip(initialUnknowns))((n, z0) => solved.flatMap(_.get(n)).fold(Right(z0): Either[RestoreFailure, Double])(v =>
                  v.numOpt.filter(_.isFinite).toRight(RestoreFailure.Invalid(s"unknown $n not a finite number"))))
      values <- parameters.validate(config).left.map(RestoreFailure.Parameters(_))
    yield EquationModel(this, y, EquationModel.withEffects(equations, parameterVector(values), latched.toSet), latched.toSet, z)

  private def traverse[A, B](as: Vector[A])(f: A => Either[RestoreFailure, B]): Either[RestoreFailure, Vector[B]] =
    as.foldLeft(Right(Vector.empty): Either[RestoreFailure, Vector[B]])((acc, a) => acc.flatMap(bs => f(a).map(bs :+ _)))

/** Loading of equation-defined plant models. */
object EquationKind:

  /** The one document format this version reads. */
  private val Format = 1

  /** The shortest `maxStep` a document may give, s. */
  val LeastStep: Double = 1e-6
  /** The most steps one cycle may take: past it the cycle is refused, not run for minutes. */
  val MaxSteps: Int = 1000000

  /** A plant model kind from its JSON document, or every fault found in it (refused as a whole).
   *
   *  @param json the document
   *  @return the kind, or the failures, never empty
   */
  def load(json: String): Either[Vector[LoadFailure], EquationKind] =
    Try(upickle.default.read[Definition](json)).toEither.left.map(e => Vector(Malformed(Option(e.getMessage).getOrElse(e.toString))))
      .flatMap(d => if d.format != Format then Left(Vector(UnsupportedFormat(d.format))) else check(d))

  private final case class Parsed(where: String, text: String, tree: _Expression)

  private def check(d: Definition): Either[Vector[LoadFailure], EquationKind] =
    val vocabulary = d.parameters.map(_.name) ++ d.mvs.map(_.name) ++ d.states.map(_.name) ++ d.unknowns.map(_.name) ++
      d.algebra.map(_.name)
    val allNames   = vocabulary ++ d.pvs.map(_.name) ++ d.alarms.map(_.name)
    val base       = (d.parameters.map(_.name) ++ d.mvs.map(_.name) ++ d.states.map(_.name) ++ d.unknowns.map(_.name)).toSet
    val algebraAll = d.algebra.map(_.name)

    val names = allNames.diff(allNames.distinct).distinct.map(DuplicateName(_)) ++
      vocabulary.distinct.filterNot(Expressions.isVariable).map(NotAVariableName(_))
    val empty = Vector("mvs" -> d.mvs.isEmpty, "pvs" -> d.pvs.isEmpty).collect { case (s, true) => Empty(s) }
    val integration =
      Vector(Option.when(d.integration.method != "RK4")(Integration(s"method ${d.integration.method}: only RK4 runs")),
             Option.when(d.integration.substeps < 1 || d.integration.substeps > 10000)(
               Integration(s"substeps ${d.integration.substeps}: 1 to 10000")),
             d.integration.maxStep.filterNot(h => h.isFinite && h >= EquationKind.LeastStep).map(h =>
               Integration(s"maxStep $h: at least ${EquationKind.LeastStep} s"))).flatten

    val specs  = d.parameters.map(p => ParameterSpec(p.name, p.unit, ParameterKind.Real(p.min, p.max), ParameterValue.Real(p.default), p.description))
    val schema = ParameterSchema.checked(specs)
    val mvDescriptors = d.mvs.map(v => VariableDescriptor(v.name, VariableKind.MV, v.unit, ValueRange(v.range(0), v.range(1)), v.initial,
                                                          Some(v.rate), v.deadBand, v.learnBand.map((lo, hi) => ValueRange(lo, hi))))
    val mvChecks = mvDescriptors.flatMap(v => VariableDescriptor.check(v).left.toOption.map(Descriptor(_)))

    // Each expression with the names it may use: the base vocabulary, and the algebra entries above it.
    val algebraParsed = d.algebra.zipWithIndex.map((a, k) => (s"algebra ${a.name}", a.expr, base ++ algebraAll.take(k)))
    val others = d.states.map(s => (s"state ${s.name}", s.derivative, base ++ algebraAll)) ++
      d.unknowns.map(u => (s"unknown ${u.name}", u.residual, base ++ algebraAll)) ++
      d.pvs.map(p => (s"pv ${p.name}", p.expr, base ++ algebraAll)) ++
      d.alarms.map(a => (s"alarm ${a.name}", a.condition, base ++ algebraAll))
    val parsed = (algebraParsed ++ others).map { (where, text, allowed) =>
      Expressions.parse(text) match
        case Left(message) => Left(Vector(ParseError(where, text, message)))
        case Right(tree) =>
          val unknown = Expressions.names(tree).filterNot(allowed).map { n =>
            if algebraAll.contains(n) then ForwardReference(where, n) else UnknownName(where, n)
          }
          Either.cond(unknown.isEmpty, Parsed(where, text, tree), unknown)
    }
    val alarmShapes = d.alarms.flatMap { a =>
      parsed.collectFirst { case Right(p) if p.where == s"alarm ${a.name}" => p.tree }.toVector.flatMap {
        case _Comparison(_, op, _) if op != CompareOp.Ne => Vector.empty
        case _                                           => Vector(NotAComparison(a.name, a.condition))
      }
    }
    val effects = d.alarms.flatMap(a => a.effects.flatMap { e =>
      specs.find(_.name == e.parameter) match
        case None       => Vector(UnknownParameter(s"alarm ${a.name}", e.parameter))
        case Some(spec) => spec.accept(ParameterValue.Real(e.value)).left.toOption.map(Parameter(_)).toVector
    })
    val phases = d.phases.flatMap(ph => ph.mv.toVector.sortBy(_._1).flatMap { (n, v) =>
      d.mvs.find(_.name == n) match
        case None                                            => Vector(UnknownMv(ph.name, n))
        case Some(mv) if !(mv.range(0) <= v && v <= mv.range(1)) => Vector(PresetOutOfRange(ph.name, n, v))
        case Some(_)                                         => Vector.empty
    })

    val found = names ++ empty ++ integration ++ schema.left.toOption.toVector.flatten.map(Parameter(_)) ++ mvChecks ++
      parsed.flatMap(_.left.toOption.toVector.flatten) ++ alarmShapes ++ effects ++ phases
    if found.nonEmpty then Left(found)
    else build(d, parsed.collect { case Right(p) => p }, schema.getOrElse(ParameterSchema.empty), mvDescriptors)

  private def build(d: Definition, parsed: Vector[Parsed], schema: ParameterSchema,
                    mvs: Vector[VariableDescriptor]): Either[Vector[LoadFailure], EquationKind] =
    val vars = d.states.map(_.name) ++ d.mvs.map(_.name) ++ d.parameters.map(_.name) ++ d.unknowns.map(_.name) ++
      d.algebra.map(_.name)
    // A residual compiles term by term: the solve certifies its root against the terms' size.
    def each(trees: Vector[_Expression]) =
      trees.foldLeft(Option(Vector.empty[Array[Double] => Double]))((acc, t) => acc.zip(Expressions.compiled(t, vars)).map(_ :+ _))
    val compiled = parsed.map(p => p.where -> (p.tree match
      case _Comparison(l, _, r)                 => each(Vector(l, r))
      case tree if p.where.startsWith("unknown ") => each(Expressions.terms(tree))
      case tree                                 => each(Vector(tree))
    ))
    val declined = parsed.zip(compiled).collect { case (p, (_, None)) => NotCompilable(p.where, p.text) }
    if declined.nonEmpty then Left(declined)
    else
      val closures = compiled.collect { case (where, Some(fs)) => where -> fs }.toMap
      def one(where: String) = closures.getOrElse(where, Vector.empty)
      val alarms = d.alarms.map { a =>
        val sides = one(s"alarm ${a.name}")
        val op = parsed.collectFirst { case Parsed(w, _, _Comparison(_, o, _)) if w == s"alarm ${a.name}" => o }.getOrElse(CompareOp.Gt)
        CompiledAlarm(a.name, sides(0), op, sides(1), a.latch,
                      a.effects.map(e => d.parameters.indexWhere(_.name == e.parameter) -> e.value))
      }
      val equations = Equations(d.states.map(_.name), d.mvs.map(_.name), d.parameters.map(_.name), d.unknowns.map(_.name),
                                d.algebra.map(_.name), d.algebra.map(a => one(s"algebra ${a.name}")(0)),
                                d.unknowns.map(u => one(s"unknown ${u.name}")), d.states.map(s => one(s"state ${s.name}")(0)),
                                d.pvs.map(p => p.name -> one(s"pv ${p.name}")(0)), alarms)
      // A PV's initial value is what its expression gives at the initial state: computed, not written; the
      // unknowns solved there are the first warm start of every run.
      equations.vector(d.states.map(_.initial).toArray, d.mvs.map(_.initial).toArray, d.parameters.map(_.default).toArray,
                       d.unknowns.map(_.initial).toArray) match
        case Left(why) => Left(Vector(Unsolved(s"at the initial state, $why")))
        case Right(x0) =>
          val pvs = d.pvs.zip(equations.pvs).map { case (p, (_, f)) =>
            VariableDescriptor(p.name, VariableKind.PV, p.unit, ValueRange(p.range(0), p.range(1)), f(x0), None)
          }
          val pvChecks = pvs.flatMap(v => VariableDescriptor.check(v).left.toOption.map(Descriptor(_)))
          if pvChecks.nonEmpty then Left(pvChecks)
          else
            val phases = d.phases.map(ph => PhaseDescriptor(ph.name, Values(ph.mv), ph.controller))
            Right(EquationKind(d.id, d.name, schema, mvs, pvs, phases, d.diagram, equations, d.states.map(_.initial),
                               equations.unknownsOf(x0).toVector, d.integration.substeps, d.integration.maxStep))
