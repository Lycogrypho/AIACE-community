package it.grypho.scala.aiace
package contract

import org.scalatest.flatspec.AnyFlatSpec
import plantmodel.{PlantModel, PlantModelFailure, PlantModelKind, PlantStep, StepFailure}

/** The traits of AIACE Q19 are implementable as pure values, and what they promise holds for an implementation:
 *  a mismatch refused at bind, bumpless return to Auto through `applied`, snapshot / restore, purity. */
class ContractSpec extends AnyFlatSpec:

  import ContractSpec.*

  private val mv = VariableDescriptor("u", VariableKind.MV, "%", ValueRange(0, 100), 50, Some(5))
  private val pv = VariableDescriptor("y", VariableKind.PV, "%", ValueRange(0, 100), 0, None)

  private def input(cycle: Long, applied: Double, station: Station) =
    StepInput(cycle, Values.of("y" -> 0), Values.empty, Values.of("u" -> applied), station, Mode.Control,
              ParameterValues.empty)

  "A controller kind" should "refuse a plant model it cannot drive" in {
    assert(HoldKind.bind(Vector.empty, Vector(pv), ParameterValues.empty) ==
             Left(BindFailure.MissingVariable("an MV", VariableKind.MV)))
    assert(HoldKind.bind(Vector(mv), Vector(pv), ParameterValues(Map("x" -> ParameterValue.Flag(true)))) ==
             Left(BindFailure.Parameters(Vector(ParameterFailure.Unknown("x")))))
  }

  "A controller in Manual" should "track the applied MVs, so its first move in Auto is bumpless (AIACE Q12)" in {
    val start = HoldKind.bind(Vector(mv), Vector(pv), ParameterValues.empty)
    val firstAuto = start.map { c =>
      val (c1, _) = c.step(input(1, 70, Station.Manual))   // the operator moved u to 70
      val (c2, _) = c1.step(input(2, 72, Station.Manual))
      val (_, out) = c2.step(input(3, 72, Station.Auto))
      out.mv.get("u")
    }
    assert(firstAuto == Right(Some(72.0)))
  }

  "A controller" should "be a value: stepping returns a new one and leaves the old unchanged" in {
    val c = Hold(Values.of("u" -> 50))
    val (next, _) = c.step(input(1, 70, Station.Manual))
    assert(c.last.get("u").contains(50.0) && next != c)
  }

  it should "restore from its snapshot to the same next step, and refuse an unknown format" in {
    val c = Hold(Values.of("u" -> 61))
    val restored = HoldKind.restore(c.snapshot, Vector(mv), Vector(pv), ParameterValues.empty)
    assert(restored.map(_.step(input(5, 0, Station.Auto))._2.mv) == Right(Values.of("u" -> 61)))
    assert(HoldKind.restore(ujson.Obj("format" -> 9), Vector(mv), Vector(pv), ParameterValues.empty) ==
             Left(RestoreFailure.UnknownFormat("9")))
  }

  "Job.run" should "carry what a job computes, and turn what it throws into a refused result (AIACE F_0161)" in {
    def job(ticket: Long, work: () => JobOutcome): Job = new Job:
      def id: Long          = ticket
      def lane: JobLane     = JobLane.Fit
      def run(): JobOutcome = work()
    assert(Job.run(job(1, () => ContractSpec.Done(7))) == JobResult(1, Right(ContractSpec.Done(7))))
    val failed = Job.run(job(2, () => throw IllegalStateException("boom")))
    assert(failed.id == 2 && failed.outcome.left.exists(_.contains("boom")), failed)
  }

  "A plant model" should "step as a value and refuse a step that leaves the finite numbers" in {
    val lag = FirstOrderKind.instantiate(ParameterValues.empty)
    val stepped = lag.flatMap(_.step(Values.of("u" -> 100), 1.0))
    assert(stepped.map(_.pv.get("y").exists(y => y > 0 && y < 100)) == Right(true))
    assert(lag.flatMap(_.step(Values.of("u" -> Double.PositiveInfinity), 1.0)) ==
             Left(StepFailure.NotFinite("y")))
    assert(lag.flatMap(_.step(Values.empty, 1.0)) == Left(StepFailure.MissingInput("u")))
    assert(lag.flatMap(_.step(Values.of("u" -> 1), 0.0)) == Left(StepFailure.InvalidTimeStep(0.0)))
  }

object ContractSpec:

  /** A job's outcome, for [[Job.run]]'s test. */
  final case class Done(n: Int) extends JobOutcome

  /** A controller that proposes the last MVs it saw applied: the smallest bumpless one. */
  final case class Hold(last: Values) extends Controller:
    def cvs: Vector[CvDescriptor] = Vector.empty
    def mode: Mode                = Mode.Control
    def step(in: StepInput): (Controller, StepOutput) =
      val next = if in.station == Station.Manual then in.applied else last
      (Hold(next), StepOutput(next, ControllerStatus("holding", None, "", true), Vector.empty, None))
    def snapshot: ujson.Value = ujson.Obj("format" -> 1, "last" -> upickle.default.writeJs(last))

  object HoldKind extends ControllerKind:
    def id: String                  = "hold"
    def name: String                = "Hold"
    def parameters: ParameterSchema = ParameterSchema.empty
    def bind(mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
             config: ParameterValues): Either[BindFailure, Controller] =
      for
        _ <- parameters.validate(config).left.map(BindFailure.Parameters(_))
        _ <- Either.cond(mvs.nonEmpty, (), BindFailure.MissingVariable("an MV", VariableKind.MV))
      yield Hold(Values(mvs.map(d => d.name -> d.initial).toMap))
    def restore(snapshot: ujson.Value, mvs: Vector[VariableDescriptor], pvs: Vector[VariableDescriptor],
                config: ParameterValues): Either[RestoreFailure, Controller] =
      snapshot.objOpt.flatMap(_.get("format")).map(_.toString) match
        case Some("1") =>
          snapshot.objOpt.flatMap(_.get("last")).map(j => Hold(upickle.default.read[Values](j)))
            .toRight(RestoreFailure.Invalid("no last MVs"))
        case other => Left(RestoreFailure.UnknownFormat(other.getOrElse("none")))

  /** dy/dt = (u - y) / tau, integrated exactly over dt. */
  final case class FirstOrder(y: Double, tau: Double) extends PlantModel:
    def step(applied: Values, dt: Double): Either[StepFailure, PlantStep] =
      for
        _  <- Either.cond(dt > 0 && dt.isFinite, (), StepFailure.InvalidTimeStep(dt))
        u  <- applied.get("u").toRight(StepFailure.MissingInput("u"))
        y1  = u + (y - u) * math.exp(-dt / tau)
        _  <- Either.cond(y1.isFinite, (), StepFailure.NotFinite("y"))
      yield PlantStep(FirstOrder(y1, tau), Values.of("y" -> y1), Map.empty)
    def withParameters(values: ParameterValues): Either[PlantModelFailure, PlantModel] =
      if values.byName.isEmpty then Right(this)
      else Left(PlantModelFailure.Parameters(values.byName.keys.toVector.sorted.map(ParameterFailure.Unknown(_))))
    def snapshot: ujson.Value = ujson.Obj("format" -> 1, "y" -> y)

  object FirstOrderKind extends PlantModelKind:
    def id: String                       = "first-order"
    def name: String                     = "First-order lag"
    def parameters: ParameterSchema      = ParameterSchema.empty
    def mvs: Vector[VariableDescriptor]  = Vector(VariableDescriptor("u", VariableKind.MV, "%", ValueRange(0, 100), 0, Some(5)))
    def pvs: Vector[VariableDescriptor]  = Vector(VariableDescriptor("y", VariableKind.PV, "%", ValueRange(0, 100), 0, None))
    def phases: Vector[PhaseDescriptor]  = Vector.empty
    def diagram: Option[String]          = None
    def instantiate(config: ParameterValues): Either[PlantModelFailure, PlantModel] =
      parameters.validate(config).left.map(PlantModelFailure.Parameters(_)).map(_ => FirstOrder(0, 10))
    def restore(snapshot: ujson.Value, config: ParameterValues): Either[RestoreFailure, PlantModel] =
      snapshot.objOpt.flatMap(_.get("y")).flatMap(_.numOpt).map(FirstOrder(_, 10))
        .toRight(RestoreFailure.Invalid("no y"))
