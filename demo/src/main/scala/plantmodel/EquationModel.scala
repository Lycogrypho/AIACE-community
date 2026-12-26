package it.grypho.scala.aiace
package plantmodel

import contract.*

/** An equation-defined plant model at one instant: an immutable value whose `step` returns the next one.
 *  Always ideal - noise belongs to the link (AIACE Q4).
 *
 *  @param kind       the kind it was made by
 *  @param states     the states, in the document's order
 *  @param parameters the parameters in force, alarm effects included, in the document's order
 *  @param latched    the latching alarms raised so far in the run
 *  @param unknowns   the algebraic unknowns' last solution, the next solve's warm start (AIACE F_0037)
 */
final case class EquationModel(kind: EquationKind, states: Vector[Double], parameters: Vector[Double],
                               latched: Set[String], unknowns: Vector[Double]) extends PlantModel:

  private def equations = kind.equations

  def step(applied: Values, dt: Double): Either[StepFailure, PlantStep] =
    for
      _ <- Either.cond(dt > 0 && dt.isFinite, (), StepFailure.InvalidTimeStep(dt))
      u <- equations.mvs.foldLeft(Right(Vector.empty): Either[StepFailure, Vector[Double]]) { (acc, n) =>
             acc.flatMap(us => applied.get(n) match
               case None                   => Left(StepFailure.MissingInput(n))
               case Some(v) if !v.isFinite => Left(StepFailure.NotFinite(n))
               case Some(v)                => Right(us :+ v))
           }
      (ua, qa) = (u.toArray, parameters.toArray)
      steps   <- kind.steps(dt).toRight(StepFailure.InvalidTimeStep(dt))
      (y, z)  <- equations.rk4(states.toArray, ua, qa, unknowns.toArray, dt, steps).left.map(StepFailure.NotSolved(_))
      _      <- equations.states.zip(y).collectFirst { case (n, v) if !v.isFinite => n }.toLeft(()).left.map(StepFailure.NotFinite(_))
      x      <- equations.vector(y, ua, qa, z).left.map(StepFailure.NotSolved(_))
      solved  = equations.unknownsOf(x)
      _      <- equations.unknowns.zip(solved).collectFirst { case (n, v) if !v.isFinite => n }.toLeft(()).left.map(StepFailure.NotFinite(_))
      pv      = equations.pvs.map((n, f) => n -> f(x))
      _      <- pv.collectFirst { case (n, v) if !v.isFinite => n }.toLeft(()).left.map(StepFailure.NotFinite(_))
    yield
      val raised  = equations.alarms.filter(_.holds(x)).map(_.name).toSet
      val latched = this.latched ++ raised.filter(n => equations.alarms.exists(a => a.latch && a.name == n))
      val next    = EquationModel(kind, y.toVector, EquationModel.withEffects(equations, parameters, raised ++ latched), latched,
                                  solved.toVector)
      PlantStep(next, Values(pv.toMap), equations.alarms.map(a => a.name -> (raised(a.name) || latched(a.name))).toMap)

  def withParameters(values: ParameterValues): Either[PlantModelFailure, PlantModel] =
    val failures = values.byName.toVector.sortBy(_._1).flatMap { (n, v) =>
      kind.parameters.specs.find(_.name == n) match
        case None       => Vector(ParameterFailure.Unknown(n))
        case Some(spec) => spec.accept(v).left.toOption.toVector
    }
    if failures.nonEmpty then Left(PlantModelFailure.Parameters(failures))
    else
      // The parameters are in the compiled vector (AIACE Q34): nothing to recompile. A latched alarm's effect still
      // wins over a value set by hand - a broken membrane stays broken.
      val q = equations.parameters.zip(parameters).map((n, old) => values.real(n).getOrElse(old))
      Right(copy(parameters = EquationModel.withEffects(equations, q, latched)))

  def snapshot: ujson.Value =
    val base = ujson.Obj(
      "format"  -> EquationModel.SnapshotFormat,
      "states"  -> ujson.Obj.from(equations.states.zip(states).map((n, v) => n -> ujson.Num(v))),
      "latched" -> ujson.Arr.from(latched.toVector.sorted.map(ujson.Str(_)))
    )
    // Only a warm start, so optional: a snapshot of a model without unknowns is as before AIACE F_0037.
    if unknowns.isEmpty then base
    else
      base("unknowns") = ujson.Obj.from(equations.unknowns.zip(unknowns).map((n, v) => n -> ujson.Num(v)))
      base

/** What [[EquationModel]] shares across instants. */
object EquationModel:

  /** The snapshot format this version writes and reads. */
  val SnapshotFormat = 1

  /** The parameters after the effects of the given alarms (AIACE Q20: an effect sets a parameter for the rest of
   *  the run).
   *
   *  @param equations the model's equations
   *  @param q         the parameters
   *  @param raised    the alarms whose effects apply
   */
  private[plantmodel] def withEffects(equations: Equations, q: Vector[Double], raised: Set[String]): Vector[Double] =
    equations.alarms.filter(a => raised(a.name)).flatMap(_.effects).foldLeft(q)((acc, e) => acc.updated(e._1, e._2))
