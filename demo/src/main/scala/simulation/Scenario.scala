package it.grypho.scala.aiace
package simulation

import contract.*
import plantmodel.PlantModelKind

import scala.annotation.tailrec
import scala.util.Try

/** Why a scenario document was refused (AIACE Q21: unknown kinds or names refuse it at load). `index` is the
 *  event's position in `events`, from 0.
 */
enum ScenarioFailure:
  /** Not JSON, not an object, a missing field or an unknown key. */
  case Malformed(detail: String)
  /** A `format` this version does not read. */
  case UnsupportedFormat(found: Int)
  /** An event that is not an object with `at` and exactly one kind, or whose `at` is not a cycle. */
  case EventShape(index: Int, detail: String)
  /** A kind no scenario has. */
  case UnknownKind(index: Int, kind: String)
  /** A phase, MV, PV, CV or parameter the plant model or the controller does not have. */
  case UnknownName(index: Int, kind: String, name: String)
  /** A value outside the variable's range, or not finite. */
  case OutOfRange(index: Int, name: String, value: Double)
  /** A value of the wrong form: a mode that is no mode, a stop that is not `true`. */
  case BadValue(index: Int, detail: String)
  /** A parameter value refused by its schema. */
  case Parameter(index: Int, failure: ParameterFailure)
  /** An event earlier than the one before it: `events` are in order of `at`. */
  case OutOfOrder(index: Int)

/** A timed script of what the user could do by hand, plus scripted link offsets (AIACE DesignNotes Q21, AIACE Q36):
 *  repeatable runs, and autotuning's fixed test case (AIACE Q18). Made by [[Scenario.load]].
 *
 *  @param name        its name
 *  @param description one line for the UI
 *  @param events      each command with the cycle it is applied before, in order
 *  @param stopAt      the cycle the run stops at, if the scenario says
 */
final case class Scenario(name: String, description: String, events: Vector[(Long, Command)], stopAt: Option[Long]):

  private val byCycle = events.groupMap(_._1)(_._2)

  /** The commands to apply before a cycle, in the scenario's order.
   *
   *  @param cycle the cycle
   */
  def due(cycle: Long): Vector[Command] = byCycle.getOrElse(cycle, Vector.empty)

/** Loading and playing scenarios. */
object Scenario:

  /** The one document format this version reads. */
  private val Format = 1

  private val TopKeys = Set("format", "name", "description", "events")
  private val Kinds   = Set("phase", "mode", "station", "sp", "mv", "parameter", "offset", "stop")

  /** What a scenario's names are checked against.
   *
   *  @param kind             the plant model: phases, MVs, PVs, parameters
   *  @param cvs              the controller's CVs, whose references name the setpoints
   *  @param controllerSchema the controller's parameters
   */
  final case class Context(kind: PlantModelKind, cvs: Vector[CvDescriptor], controllerSchema: ParameterSchema)

  /** A scenario played headless.
   *
   *  @param simulation the simulation at the end
   *  @param cycles     the cycles run
   *  @param events     the scenario's events as applied or refused, each with the cycle it preceded
   *  @param stopped    whether the scenario's `stop` ended it, rather than the cycle budget
   */
  final case class Played(simulation: Simulation, cycles: Vector[Cycle], events: Vector[(Long, Event)], stopped: Boolean)

  private enum Parsed:
    case Commands(commands: Vector[Command])
    case Stop

  /** The most events a scenario may hold: a document from the page is untrusted input (AIACE F_0152, as AIACE F_0131's import);
   *  the shipped ones hold a few dozen. */
  val MaxEvents = 10000

  /** The latest cycle an event may name - three years at a second a cycle; the longest shipped scenario stops at
   *  28 800. */
  val MaxCycle = 100000000L

  /** A refusal in words, for the page (AIACE F_0067: it showed `UnknownName(4,sp,FT2)`); events counted from 1.
   *
   *  @param f the failure
   */
  def describe(f: ScenarioFailure): String =
    import ScenarioFailure.*
    f match
      case Malformed(d)            => s"not a scenario: $d"
      case UnsupportedFormat(n)    => s"format $n is not one this version reads"
      case EventShape(i, d)        => s"event ${i + 1}: $d"
      case UnknownKind(i, k)       => s"event ${i + 1}: no event kind '$k'"
      case UnknownName(i, k, n)    => s"event ${i + 1}: no $k named $n"
      case OutOfRange(i, n, v)     => s"event ${i + 1}: $v is outside $n's range"
      case BadValue(i, d)          => s"event ${i + 1}: $d"
      case Parameter(i, p)         => s"event ${i + 1}: $p"
      case OutOfOrder(i)           => s"event ${i + 1} comes before the one above it"

  /** A scenario from its JSON document, checked against what it will drive, or every fault found.
   *
   *  @param json    the document
   *  @param context the plant model and the controller it is written for
   *  @return the scenario, or the failures, never empty
   */
  def load(json: String, context: Context): Either[Vector[ScenarioFailure], Scenario] =
    import ScenarioFailure.*
    Try(ujson.read(json)).toEither.left.map(e => Vector(Malformed(Option(e.getMessage).getOrElse(e.toString))))
      .flatMap(_.objOpt.toRight(Vector(Malformed("not a JSON object"))))
      .flatMap { doc =>
        doc.get("format").flatMap(_.numOpt) match
          case None                       => Left(Vector(Malformed("no format")))
          case Some(f) if f != Format     => Left(Vector(UnsupportedFormat(f.toInt)))
          case Some(_) =>
            val keys   = doc.keys.toVector.filterNot(TopKeys).map(k => Malformed(s"unknown key '$k'"))
            val name   = doc.get("name").flatMap(_.strOpt)
            val events = doc.get("events").flatMap(_.arrOpt).map(_.toVector)
            val shape  = Vector(Option.when(name.isEmpty)(Malformed("no name")), Option.when(events.isEmpty)(Malformed("no events")),
                                Option.when(events.exists(_.size > MaxEvents))(Malformed(s"at most $MaxEvents events"))).flatten
            val parsed = events.getOrElse(Vector.empty).take(MaxEvents).zipWithIndex.map((e, i) => event(e, i, context).map(p => (i, p)))
            val good   = parsed.collect { case Right((i, (at, p))) => (i, at, p) }
            val order  = good.zip(good.drop(1)).collect { case ((_, a, _), (j, b, _)) if b < a => OutOfOrder(j) }
            val found  = keys ++ shape ++ parsed.flatMap(_.left.toOption.toVector.flatten) ++ order
            if found.nonEmpty then Left(found)
            else
              val commands = good.flatMap { case (_, at, p) => p match
                case Parsed.Commands(cs) => cs.map(at -> _)
                case Parsed.Stop         => Vector.empty
              }
              val stop = good.collectFirst { case (_, at, Parsed.Stop) => at }
              Right(Scenario(name.getOrElse(""), doc.get("description").flatMap(_.strOpt).getOrElse(""), commands, stop))
      }

  private def event(e: ujson.Value, i: Int, ctx: Context): Either[Vector[ScenarioFailure], (Long, Parsed)] =
    import ScenarioFailure.*
    e.objOpt match
      case None => Left(Vector(EventShape(i, "not an object")))
      case Some(o) =>
        val at = o.get("at").flatMap(_.numOpt).filter(a => a.isFinite && a >= 0 && a <= MaxCycle && a == math.rint(a)).map(_.toLong)
        o.keys.toVector.filterNot(k => k == "at" || k == "unless") match
          case _ if at.isEmpty => Left(Vector(EventShape(i, s"at must be a cycle: a whole number from 0 to $MaxCycle")))
          case Vector()        => Left(Vector(EventShape(i, "no event kind")))
          case Vector(k) if !Kinds(k) => Left(Vector(UnknownKind(i, k)))
          case Vector(k)       => kind(k, o(k), i, ctx).flatMap(guarded(_, o.get("unless"), i)).map(p => (at.getOrElse(0L), p))
          case ks              => Left(Vector(EventShape(i, s"one kind per event, found ${ks.mkString(", ")}")))

  /** An event's commands under its guard (AIACE F_0152): `"unless": "model"` applies them only while the controller has
   *  no model - a scenario that learns on a fresh run goes on with the model in force when played after another. */
  private def guarded(p: Parsed, unless: Option[ujson.Value], i: Int): Either[Vector[ScenarioFailure], Parsed] =
    import ScenarioFailure.*
    (unless.map(_.strOpt), p) match
      case (None, _)                                  => Right(p)
      case (Some(Some("model")), Parsed.Commands(cs)) => Right(Parsed.Commands(cs.map(Command.UnlessModel(_))))
      case (Some(Some("model")), Parsed.Stop)         => Left(Vector(BadValue(i, "a stop takes no guard: it ends the scenario whatever the model")))
      case (Some(other), _)                           => Left(Vector(BadValue(i, s"unless ${other.getOrElse("(not a string)")}: the only guard is \"model\"")))

  private def kind(k: String, v: ujson.Value, i: Int, ctx: Context): Either[Vector[ScenarioFailure], Parsed] =
    import ScenarioFailure.*
    def one[A](a: Either[ScenarioFailure, A]) = a.left.map(Vector(_))
    def named(ranges: Map[String, ValueRange])(make: (String, Double) => Command) =
      v.objOpt.toRight(Vector(BadValue(i, s"$k: an object of names and values"))).flatMap { o =>
        val each = o.toVector.map { (n, x) =>
          (ranges.get(n), x.numOpt) match
            case (None, _)                                     => Left(UnknownName(i, k, n))
            case (_, None)                                     => Left(BadValue(i, s"$k $n: not a number"))
            case (Some(r), Some(d)) if !(d.isFinite && r.contains(d)) => Left(OutOfRange(i, n, d))
            case (Some(_), Some(d))                            => Right(make(n, d))
        }
        val bad = each.collect { case Left(f) => f }
        Either.cond(bad.isEmpty, Parsed.Commands(each.collect { case Right(c) => c }), bad)
      }
    k match
      case "phase" =>
        one(v.strOpt.toRight(BadValue(i, "phase: a name")).flatMap(n =>
          Either.cond(ctx.kind.phases.exists(_.name == n), Parsed.Commands(Vector(Command.EnterPhase(n))), UnknownName(i, k, n))))
      case "mode" =>
        one(v.strOpt.flatMap(s => Mode.values.find(_.toString == s)).map(m => Parsed.Commands(Vector(Command.SetMode(m))))
          .toRight(BadValue(i, s"mode $v: Learn, Control or Hybrid")))
      case "station" =>
        one(v.strOpt.flatMap(s => Station.values.find(_.toString == s)).map(s => Parsed.Commands(Vector(Command.SetStation(s))))
          .toRight(BadValue(i, s"station $v: Auto or Manual")))
      case "sp"     => named(CvDescriptor.referenceRanges(ctx.cvs))(Command.SetSetpoint(_, _))
      case "mv"     => named(ctx.kind.mvs.map(d => d.name -> d.range).toMap)(Command.SetManualMv(_, _))
      case "offset" =>
        named(ctx.kind.pvs.map(d => d.name -> ValueRange(Double.MinValue, Double.MaxValue)).toMap)(Command.SetOffset(_, _))
      case "parameter" =>
        v.objOpt.toRight(Vector(BadValue(i, "parameter: an object of plant.<name> / controller.<name> and values"))).flatMap { o =>
          val each = o.toVector.map((key, x) => parameter(key, x, i, ctx))
          val bad  = each.collect { case Left(f) => f }
          Either.cond(bad.isEmpty, Parsed.Commands(each.collect { case Right(c) => c }), bad)
        }
      case _ => // "stop"
        one(Either.cond(v.boolOpt.contains(true), Parsed.Stop, BadValue(i, "stop: true")))

  private def parameter(key: String, x: ujson.Value, i: Int, ctx: Context): Either[ScenarioFailure, Command] =
    import ScenarioFailure.*
    val (target, schema) = key.takeWhile(_ != '.') match
      case "plant"      => (Some(ParameterTarget.Plant), ctx.kind.parameters)
      case "controller" => (Some(ParameterTarget.Controller), ctx.controllerSchema)
      case _            => (None, ParameterSchema.empty)
    val name = key.dropWhile(_ != '.').drop(1)
    (target, schema.specs.find(_.name == name)) match
      case (Some(t), Some(spec)) =>
        val value = (spec.kind, x) match
          case (ParameterKind.Real(_, _), ujson.Num(d))                    => Some(ParameterValue.Real(d))
          case (ParameterKind.Integer(_, _), ujson.Num(d)) if d == math.rint(d) => Some(ParameterValue.Integer(d.toLong))
          case (ParameterKind.Flag, ujson.Bool(b))                         => Some(ParameterValue.Flag(b))
          case (ParameterKind.Choice(_), ujson.Str(s))                     => Some(ParameterValue.Choice(s))
          case _                                                           => None
        value.toRight(Parameter(i, ParameterFailure.WrongKind(name, spec.kind.label)))
          .flatMap(v => spec.accept(v).left.map(Parameter(i, _)))
          .map(Command.SetParameter(t, name, _))
      case _ => Left(UnknownName(i, "parameter", key))

  /** A scenario played on a simulation without a clock - what autotuning runs (AIACE Q18). Before each cycle the
   *  scenario's events for it are applied; a refused one is recorded and the run goes on; `stop` ends it
   *  before its cycle runs.
   *
   *  @param simulation the simulation to start from
   *  @param scenario   the scenario
   *  @param maxCycles  the most cycles to run, if the scenario does not stop first
   *  @return what was played, or why a cycle failed
   */
  def play(simulation: Simulation, scenario: Scenario, maxCycles: Int): Either[SimulationFailure, Played] =
    // The scenario's cycles count from the simulation's (AIACE F_0067), as in the Runner; events keep the run's own cycle.
    val from = simulation.cycle
    @tailrec def loop(sim: Simulation, cycles: Vector[Cycle], events: Vector[(Long, Event)]): Either[SimulationFailure, Played] =
      if cycles.size >= maxCycles then Right(Played(sim, cycles, events, stopped = false))
      else
        val now0 = sim.cycle
        val at   = now0 - from
        val (applied, now) = scenario.due(at).foldLeft((sim, Vector.empty[(Long, Event)])) { case ((s, es), c) =>
          s.command(c, EventSource.Scenario) match
            case Right((next, e)) => (next, es :+ (now0 -> e))
            case Left(f)          => (s, es :+ (now0 -> Simulation.refused(c, f, EventSource.Scenario)))
        }
        if scenario.stopAt.contains(at) then Right(Played(applied, cycles, events ++ now, stopped = true))
        else applied.step match
          case Left(f)              => Left(f)
          case Right((next, cycle)) => loop(next, cycles :+ cycle, events ++ now)
    loop(simulation, Vector.empty, Vector.empty)
