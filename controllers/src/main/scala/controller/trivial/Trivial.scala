package it.grypho.scala.aiace
package controller
package trivial

import contract.*

/** What the trivial kinds share: their snapshot, their refusals and their status. */
private object Trivial:

  /** The snapshot format: a trivial controller keeps nothing between cycles but its mode. */
  val SnapshotFormat = 1

  /** The MV descriptors a kind's configuration names, in its order, or the first it is not offered. */
  def bound(names: Vector[String], mvs: Vector[VariableDescriptor]): Either[BindFailure, Vector[VariableDescriptor]] =
    names.find(n => !mvs.exists(_.name == n)) match
      case Some(n) => Left(BindFailure.MissingVariable(n, VariableKind.MV))
      case None    => Right(names.flatMap(n => mvs.find(_.name == n)))

  /** The snapshot. */
  def snapshot(kind: String, mode: Mode): ujson.Value = ujson.Obj("format" -> SnapshotFormat, "kind" -> kind, "mode" -> mode.toString)

  /** The mode a snapshot of this kind holds, or why it is refused. */
  def mode(kind: String, snapshot: ujson.Value): Either[RestoreFailure, Mode] =
    val o = snapshot.objOpt
    for
      _ <- Either.cond(o.flatMap(_.get("format")).flatMap(_.numOpt).contains(SnapshotFormat.toDouble), (),
                       RestoreFailure.Invalid(s"format: $SnapshotFormat expected"))
      _ <- Either.cond(o.flatMap(_.get("kind")).flatMap(_.strOpt).contains(kind), (), RestoreFailure.Invalid(s"kind: $kind expected"))
      m <- o.flatMap(_.get("mode")).flatMap(_.strOpt).flatMap(s => Mode.values.find(_.toString == s))
             .toRight(RestoreFailure.Invalid("mode: one of the modes"))
    yield m

  /** The applied value of each MV, as proposed: what holding them means. */
  def applied(mvs: Vector[VariableDescriptor], in: StepInput): Values =
    Values(mvs.flatMap(d => in.applied.get(d.name).map(d.name -> _)).toMap)

  /** The status of a cycle. */
  def status(in: StepInput, phase: String, message: String): ControllerStatus =
    if in.mode == Mode.Off then ControllerStatus(Common.Off, None, Common.OffMessage, ready = true)
    else ControllerStatus(phase, None, message, ready = true)

/** The kind `hold` (AIACE ACA-54, AIACE F_0176): it proposes the outputs the PLC applied, so commissioning can check the whole
 *  chain - the link, the handshakes, the record - without moving anything. No CVs, no parameters.
 *
 *  @param mvs the MVs it holds, in order
 */
final case class HoldKind(mvs: Vector[String]) extends ControllerKind:
  def id: String                    = "hold"
  def name: String                  = "Hold the applied outputs"
  val parameters: ParameterSchema   = ParameterSchema.empty
  override def cvKinds: Vector[CvKind] = Vector.empty

  def bind(mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
           config: ParameterValues): Either[BindFailure, Controller] =
    Trivial.bound(this.mvs, mvs).map(HoldController(_, Mode.Control))

  def restore(snapshot: ujson.Value, mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
              config: ParameterValues): Either[RestoreFailure, Controller] =
    Trivial.mode(id, snapshot).flatMap(m => Trivial.bound(this.mvs, mvs).left.map(f => RestoreFailure.Invalid(f.toString))
      .map(HoldController(_, m)))

/** A `hold` controller.
 *
 *  @param mvs  its MVs
 *  @param mode its mode
 */
final case class HoldController(mvs: Vector[VariableDescriptor], mode: Mode) extends Controller:
  def cvs: Vector[CvDescriptor] = Vector.empty
  def step(in: StepInput): (Controller, StepOutput) =
    (copy(mode = in.mode), StepOutput(Trivial.applied(mvs, in), Trivial.status(in, "holding", "the applied outputs, held"),
                                      Vector.empty, None))
  def snapshot: ujson.Value = Trivial.snapshot("hold", mode)

/** What a `follow` controller is configured with.
 *
 *  @param mvs    the MVs it drives, in order
 *  @param inputs the inputs an MV may follow, in order
 */
final case class FollowConfig(mvs: Vector[String], inputs: Vector[String])

/** The kind `follow` (AIACE ACA-54, AIACE F_0176): each output follows an input, scaled - `gain * input + offset`, clamped to the
 *  output's range - so commissioning sees a value travel from the PLC through the controller and back. No CVs. In Off, or
 *  when its input is missing or not measured (NaN, infinite: AIACE F_0235), an output holds its applied value.
 *
 *  @param config its MVs and inputs
 */
final case class FollowKind(config: FollowConfig) extends ControllerKind:
  def id: String                       = "follow"
  def name: String                     = "Follow an input, scaled"
  override def cvKinds: Vector[CvKind] = Vector.empty

  import Common.*

  val parameters: ParameterSchema = ParameterSchema(config.mvs.flatMap { n =>
    (config.inputs.headOption.toVector.map(first =>
      ParameterSpec(s"source_$n", "", ParameterKind.Choice(config.inputs), ParameterValue.Choice(first), s"the input $n follows")) ++
      Vector(real(s"gain_$n", "", -1e6, 1e6, 1, s"$n per unit of its input"), real(s"offset_$n", "", -1e9, 1e9, 0, s"$n at a zero input")))
      .map(_.per(ParameterScope.Mv(n)))
  })

  /** The value each MV takes from its input, by name, with its parameters completed by the defaults.
   *
   *  @param in the cycle
   */
  private[trivial] def follow(mvs: Vector[VariableDescriptor], in: StepInput): Values =
    val v = parameters.validate(in.parameters).getOrElse(parameters.defaults)
    Values(mvs.flatMap { d =>
      // An input not measured (NaN, infinite) is no input: the output holds its applied value (AIACE F_0235).
      val target = v.choice(s"source_${d.name}").flatMap(s => in.pv.get(s)).filter(_.isFinite)
        .map(x => v.number(s"gain_${d.name}") * x + v.number(s"offset_${d.name}"))
        .filter(_.isFinite).map(x => math.max(d.range.lo, math.min(d.range.hi, x)))
      target.orElse(in.applied.get(d.name)).map(d.name -> _)
    }.toMap)

  def bind(mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
           values: ParameterValues): Either[BindFailure, Controller] =
    for
      _     <- config.inputs.find(n => !pvs.exists(_.name == n)).map(n => BindFailure.MissingVariable(n, VariableKind.PV)).toLeft(())
      _     <- Either.cond(config.inputs.nonEmpty, (), BindFailure.Unsupported("follow: no input to follow"))
      _     <- parameters.validate(values).left.map(BindFailure.Parameters(_))
      bound <- Trivial.bound(config.mvs, mvs)
    yield FollowController(this, bound, Mode.Control)

  def restore(snapshot: ujson.Value, mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
              values: ParameterValues): Either[RestoreFailure, Controller] =
    Trivial.mode(id, snapshot).flatMap(m => bind(mvs, pvs, values).left.map(f => RestoreFailure.Invalid(f.toString)).map {
      case c: FollowController => c.copy(mode = m)
      case c                   => c
    })

/** A `follow` controller.
 *
 *  @param kind its kind
 *  @param mvs  its MVs
 *  @param mode its mode
 */
final case class FollowController(kind: FollowKind, mvs: Vector[VariableDescriptor], mode: Mode) extends Controller:
  def cvs: Vector[CvDescriptor] = Vector.empty
  def step(in: StepInput): (Controller, StepOutput) =
    val out = if in.mode == Mode.Off then Trivial.applied(mvs, in) else kind.follow(mvs, in)
    (copy(mode = in.mode), StepOutput(out, Trivial.status(in, "following", "each output following its input"), Vector.empty, None))
  def snapshot: ujson.Value = Trivial.snapshot("follow", mode)
