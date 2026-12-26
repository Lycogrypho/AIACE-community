package it.grypho.scala.aiace
package simulation

import contract.*
import plantmodel.{PlantModel, PlantModelFailure, PlantModels, PlantStep, StepFailure}
import runtime.Clock

/** A controller for the loop's tests: proposes fixed MVs and remembers every input it was given; `modelled` is what it
 *  answers to `hasModel` (AIACE F_0152). */
final case class FixedController(proposal: Values, seen: Vector[StepInput] = Vector.empty, mode: Mode = Mode.Control,
                                 modelled: Boolean = false) extends Controller:
  override def hasModel: Boolean = modelled
  val cvs: Vector[CvDescriptor] = Vector(CvDescriptor("FT2", "m3/h", ValueRange(0, 2), CvKind.Setpoint, Map("FT2" -> 1.0)))
  def step(in: StepInput): (Controller, StepOutput) =
    (copy(seen = seen :+ in, mode = in.mode),
     StepOutput(proposal, ControllerStatus("controlling", None, "", ready = true), Vector.empty, None))
  def snapshot: ujson.Value = ujson.Null

/** A plant model whose every step is refused. */
object RefusingPlant extends PlantModel:
  def step(applied: Values, dt: Double): Either[StepFailure, PlantStep] = Left(StepFailure.NotFinite("x"))
  def withParameters(values: ParameterValues): Either[PlantModelFailure, PlantModel] = Right(this)
  def snapshot: ujson.Value = ujson.Null

/** A plant model whose every step throws, as a bug would (AIACE F_0051). */
object ThrowingPlant extends PlantModel:
  def step(applied: Values, dt: Double): Either[StepFailure, PlantStep] = throw IllegalArgumentException("a bug")
  def withParameters(values: ParameterValues): Either[PlantModelFailure, PlantModel] = Right(this)
  def snapshot: ujson.Value = ujson.Null

/** A plant model whose first step blocks, deaf to interruption, until `release` opens: a cycle longer than a runner's
 *  stop waits for (AIACE F_0126). `entered` opens when it blocks. */
final class BlockingPlant(inner: PlantModel, entered: java.util.concurrent.CountDownLatch,
                          release: java.util.concurrent.CountDownLatch) extends PlantModel:
  def step(applied: Values, dt: Double): Either[StepFailure, PlantStep] =
    entered.countDown()
    var waiting = true
    while waiting do
      try
        release.await()
        waiting = false
      catch case _: InterruptedException => ()
    inner.step(applied, dt)
  def withParameters(values: ParameterValues): Either[PlantModelFailure, PlantModel] = Right(this)
  def snapshot: ujson.Value = inner.snapshot

/** A clock whose time moves only when slept on, or by `cost` per reading (a cycle's computation); `onSleep` runs after
 *  each sleep, as another thread acting meanwhile would. */
final class FakeClock(var now: Long = 0L, var cost: Long = 0L) extends Clock:
  var onSleep: () => Unit = () => ()
  var sleeps              = 0
  def nanos(): Long =
    val t = now
    now += cost
    t
  def sleepUntil(deadline: Long): Unit =
    now = math.max(now, deadline)
    sleeps += 1
    onSleep()

/** The loop's shared fixtures: `uf-test` and simulations of it. */
object Fixtures:

  val kind = PlantModels.load("uf-test").fold(f => throw IllegalStateException(f.mkString), identity)

  def plant(config: ParameterValues = ParameterValues.empty): PlantModel =
    kind.instantiate(config).fold(f => throw IllegalStateException(f.toString), identity)

  def simulation(settings: Settings = Settings(), controller: Option[Controller] = None,
                 plantModel: PlantModel = plant(), controllerSchema: ParameterSchema = ParameterSchema.empty): Simulation =
    Simulation.start(kind, plantModel, controller, settings, controllerSchema = controllerSchema)
      .fold(f => throw IllegalStateException(f.toString), identity)

  def runCycles(s: Simulation, n: Int): (Simulation, Vector[Cycle]) =
    (1 to n).foldLeft((s, Vector.empty[Cycle])) { case ((sim, cs), _) =>
      sim.step.fold(f => throw IllegalStateException(f.toString), (next, c) => (next, cs :+ c))
    }

  def command(s: Simulation, c: Command): Simulation =
    s.command(c, EventSource.User).fold(f => throw IllegalStateException(f.toString), _._1)
