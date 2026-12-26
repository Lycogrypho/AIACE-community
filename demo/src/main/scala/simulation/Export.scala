package it.grypho.scala.aiace
package simulation

import contract.*
import plantmodel.PlantModelKind

import upickle.core.LinkedHashMap

import java.time.Instant

/** Why an imported document was refused (AIACE Q23: refused as a whole). `where` is the field's path. */
enum ExportFailure:
  /** Not this document's shape: not an object, a missing or mistyped field. */
  case Malformed(detail: String)
  /** A `format` this version does not read. */
  case UnsupportedFormat(found: Int)
  /** A plant model kind this server does not have. */
  case UnknownPlantModel(id: String)
  /** A controller kind this server does not have. */
  case UnknownController(id: String)
  /** A phase, MV, PV or CV the kinds do not have. */
  case UnknownName(where: String, name: String)
  /** A value outside its variable's or setting's range. */
  case OutOfRange(where: String, value: Double, range: ValueRange)
  /** A redundant value that disagrees with the state it repeats. */
  case Inconsistent(where: String)
  /** A station the run cannot be in: Auto without a controller, or in a phase holding Manual. */
  case NoController(station: String)
  /** The plant model kind refused its snapshot or parameters. */
  case PlantRefused(detail: String)
  /** The controller kind refused its snapshot or parameters. */
  case ControllerRefused(detail: String)
  /** A parameter refused by its schema. */
  case Parameter(where: String, failure: ParameterFailure)

/** The whole state of a run at one cycle as one JSON document, and back (AIACE DesignNotes Q23, AIACE Q40). */
object Export:

  /** The document format this version writes: 3 since AIACE F_0032 (the MVs in manual, `simulation.manualMvs`), so that an
   *  older AIACE refuses a document whose MVs in manual it would put back in Auto; 2 since AIACE F_0053 (the seed as a string,
   *  exact at 64 bits). */
  val Format = 3

  /** The formats it reads: 2 has no MVs in manual, 1 a numeric seed too, exact below 2^53. */
  val Readable: Set[Double] = Set(1, 2, 3)

  /** The largest cycle an imported run may stand at (AIACE F_0131): 10^12 cycles, 31 700 years at one a second, keeps the
   *  noise's draw index - the cycle times the variables drawn - exact for up to 9 000 variables. */
  val MaxCycle: Double = 1e12

  /** The kinds an import may name.
   *
   *  @param plantModels a plant model kind by id
   *  @param controllers a controller kind by id
   */
  final case class Registry(plantModels: String => Option[PlantModelKind], controllers: String => Option[ControllerKind])

  private def values(v: Values): ujson.Obj = ujson.Obj.from(v.byName.toVector.sortBy(_._1).map((n, x) => n -> ujson.Num(x)))

  private def parameters(p: ParameterValues): ujson.Obj = ujson.Obj.from(p.byName.toVector.sortBy(_._1).map { (n, v) =>
    n -> (v match
      case ParameterValue.Real(x)    => ujson.Num(x)
      case ParameterValue.Integer(k) => ujson.Num(k.toDouble)
      case ParameterValue.Flag(b)    => ujson.Bool(b)
      case ParameterValue.Choice(c)  => ujson.Str(c))
  })

  /** The document of a simulation at its current cycle.
   *
   *  @param sim       the simulation
   *  @param version   AIACE's version, as the build reports it
   *  @param recording whether it was being recorded (written, not resumed on import)
   *  @param scenario  the scenario it was following, by name (written, not resumed on import)
   */
  def document(sim: Simulation, version: String, recording: Boolean = false, scenario: Option[String] = None): ujson.Obj =
    ujson.Obj(
      "format" -> Format, "aiace_version" -> version, "exported_at" -> Instant.now().toString,
      "plant_model" -> ujson.Obj(
        "id" -> sim.kind.id, "parameters" -> parameters(sim.plantParameters), "snapshot" -> sim.plant.snapshot,
        "actuators" -> values(sim.applied), "phase" -> sim.phase.fold(ujson.Null)(ujson.Str(_))),
      "controller" -> sim.controller.fold(ujson.Null) { c =>
        ujson.Obj("id" -> sim.controllerId.getOrElse(""), "parameters" -> parameters(sim.controllerParameters),
                  "snapshot" -> c.snapshot)
      },
      "simulation" -> ujson.Obj(
        "ts" -> sim.settings.ts, "seed" -> sim.settings.seed.toString, "cycle" -> sim.cycle.toDouble,
        "noise" -> ujson.Obj("measurement" -> sim.settings.measurementNoise, "actuator" -> sim.settings.actuatorNoise),
        "rates" -> values(Values(sim.settings.rates)), "station" -> sim.station.toString, "mode" -> sim.mode.toString,
        "manual" -> values(sim.manual), "sp" -> values(sim.sp), "offsets" -> values(sim.offsets),
        // What the actuators ramp towards next cycle - in Auto the controller's last proposal, not their positions:
        // without it an imported run left the original at its first cycle (AIACE F_0089, measured).
        "commanded" -> values(sim.commanded),
        // The alarms raised at the last cycle, so a latched one is not reported raised again (AIACE F_0093).
        "raised" -> ujson.Arr.from(sim.raised.toVector.sorted.map(ujson.Str(_))),
        // The PLC's permissions (AIACE F_0163); optional on import, allowed when absent.
        "adaptation" -> sim.adaptation, "excitation" -> sim.excitation,
        // The MVs in manual (AIACE F_0032), sorted so the document reads the same every time.
        "manualMvs" -> ujson.Arr.from(sim.manualMvs.toVector.sorted.map(ujson.Str(_))),
        "recording" -> recording, "scenario" -> scenario.fold(ujson.Null)(ujson.Str(_))),
      // Redundant with plant_model.actuators, for a human reader: checked on import, never applied.
      "values" -> ujson.Obj("mv" -> values(sim.applied)))

  /** A simulation from a document, or every fault found in it: nothing is built until everything checks.
   *
   *  @param json     the document
   *  @param registry the kinds it may name
   */
  def restore(json: ujson.Value, registry: Registry): Either[Vector[ExportFailure], Simulation] =
    import ExportFailure.*
    json.objOpt match
      case None => Left(Vector(Malformed("not a JSON object")))
      case Some(doc) =>
        doc.get("format").flatMap(_.numOpt) match
          case None                   => Left(Vector(Malformed("no format")))
          case Some(f) if !Readable(f) => Left(Vector(UnsupportedFormat(f.toInt)))
          case Some(_) =>
            val pm = doc.get("plant_model").flatMap(_.objOpt)
            pm.flatMap(_.get("id")).flatMap(_.strOpt) match
              case None => Left(Vector(Malformed("no plant_model.id")))
              case Some(id) => registry.plantModels(id) match
                case None       => Left(Vector(UnknownPlantModel(id)))
                case Some(kind) => check(doc, pm.getOrElse(LinkedHashMap[String, ujson.Value]()), kind, registry)

  private def check(doc: LinkedHashMap[String, ujson.Value], pm: LinkedHashMap[String, ujson.Value], kind: PlantModelKind,
                    registry: Registry): Either[Vector[ExportFailure], Simulation] =
    import ExportFailure.*
    val found = Vector.newBuilder[ExportFailure]
    def obj(v: Option[ujson.Value], where: String): LinkedHashMap[String, ujson.Value] =
      v.flatMap(_.objOpt).getOrElse { found += Malformed(s"no $where"); LinkedHashMap[String, ujson.Value]() }
    def num(v: Option[ujson.Value], where: String): Double =
      v.flatMap(_.numOpt).getOrElse { found += Malformed(s"no number $where"); Double.NaN }
    def within(where: String, v: Double, r: ValueRange): Double =
      if !(v.isFinite && r.contains(v)) then found += OutOfRange(where, v, r)
      v
    def named(o: LinkedHashMap[String, ujson.Value], where: String, ranges: Map[String, ValueRange]): Values =
      Values(o.toVector.flatMap { (n, v) =>
        ranges.get(n) match
          case None    => found += UnknownName(where, n); None
          case Some(r) => Some(n -> within(s"$where.$n", num(Some(v), s"$where.$n"), r))
      }.toMap)
    def parameterValues(o: LinkedHashMap[String, ujson.Value], schema: ParameterSchema, where: String): ParameterValues =
      val supplied = o.toVector.flatMap { (n, v) =>
        schema.specs.find(_.name == n) match
          case None => found += Parameter(where, ParameterFailure.Unknown(n)); None
          case Some(spec) =>
            val value = (spec.kind, v) match
              case (ParameterKind.Real(_, _), ujson.Num(d))                         => Some(ParameterValue.Real(d))
              case (ParameterKind.Integer(_, _), ujson.Num(d)) if d == math.rint(d) => Some(ParameterValue.Integer(d.toLong))
              case (ParameterKind.Flag, ujson.Bool(b))                              => Some(ParameterValue.Flag(b))
              case (ParameterKind.Choice(_), ujson.Str(s))                          => Some(ParameterValue.Choice(s))
              case _                                                                => None
            if value.isEmpty then found += Parameter(where, ParameterFailure.WrongKind(n, spec.kind.label))
            value.map(n -> _)
      }
      schema.validate(ParameterValues(supplied.toMap)) match
        case Right(all) => all
        case Left(fs)   => fs.foreach(f => found += Parameter(where, f)); ParameterValues.empty

    val mvRanges = kind.mvs.map(d => d.name -> d.range).toMap
    val pvRanges = kind.pvs.map(d => d.name -> ValueRange(Double.MinValue, Double.MaxValue)).toMap

    val plantParams = parameterValues(obj(pm.get("parameters"), "plant_model.parameters"), kind.parameters, "plant_model.parameters")
    val plant = kind.restore(pm.getOrElse("snapshot", ujson.Null), plantParams).left.map(f => found += PlantRefused(f.toString)).toOption
    val actuatorsObj = obj(pm.get("actuators"), "plant_model.actuators")
    kind.mvs.filterNot(d => actuatorsObj.contains(d.name)).foreach(d => found += Malformed(s"no plant_model.actuators.${d.name}"))
    val actuators = named(actuatorsObj, "plant_model.actuators", mvRanges)
    val phase = pm.get("phase").flatMap(_.strOpt)
    phase.filterNot(p => kind.phases.exists(_.name == p)).foreach(p => found += UnknownName("plant_model.phase", p))

    val controller = doc.get("controller").flatMap(_.objOpt).flatMap { c =>
      val id = c.get("id").flatMap(_.strOpt).getOrElse("")
      registry.controllers(id) match
        case None => found += UnknownController(id); None
        case Some(ck) =>
          val params = parameterValues(obj(c.get("parameters"), "controller.parameters"), ck.parameters, "controller.parameters")
          ck.restore(c.getOrElse("snapshot", ujson.Null), kind.mvs, kind.pvs, params)
            .left.map(f => found += ControllerRefused(f.toString)).toOption.map(ctl => (id, ck, ctl, params))
    }

    val s       = obj(doc.get("simulation"), "simulation")
    val ts      = within("simulation.ts", num(s.get("ts"), "simulation.ts"), ValueRange(1e-6, 1e6))
    val noise   = obj(s.get("noise"), "simulation.noise")
    val level   = ValueRange(0, Simulation.MaxNoise)
    val meas    = within("simulation.noise.measurement", num(noise.get("measurement"), "simulation.noise.measurement"), level)
    val act     = within("simulation.noise.actuator", num(noise.get("actuator"), "simulation.noise.actuator"), level)
    // Format 2 writes the seed as a string (AIACE F_0053); format 1's number is read as before.
    val seed    = s.get("seed").flatMap(v => v.strOpt.flatMap(_.toLongOption).orElse(v.numOpt.filter(d => d == math.rint(d)).map(_.toLong)))
                   .getOrElse { found += Malformed("simulation.seed: a whole number, written as a string"); 0L }
    val cycle   = within("simulation.cycle", num(s.get("cycle"), "simulation.cycle"), ValueRange(0, Export.MaxCycle))
    // A whole number, as the seed: a fraction was truncated (AIACE F_0093).
    if cycle.isFinite && cycle != math.rint(cycle) then found += Malformed("simulation.cycle: a whole number")
    val station = s.get("station").flatMap(_.strOpt).flatMap(v => Station.values.find(_.toString == v))
    val mode    = s.get("mode").flatMap(_.strOpt).flatMap(v => Mode.values.find(_.toString == v))
    if station.isEmpty then found += Malformed("simulation.station: Auto or Manual")
    if mode.isEmpty then found += Malformed("simulation.mode: Off, Learn, Control or Hybrid")
    // Optional (AIACE F_0163): a document written before has none, and both are allowed, as they were.
    def permission(name: String) = s.get(name).fold(true) { v =>
      v.boolOpt.getOrElse { found += Malformed(s"simulation.$name: true or false"); true }
    }
    val adaptation = permission("adaptation")
    val excitation = permission("excitation")
    if station.contains(Station.Auto) && (controller.isEmpty ||
        phase.flatMap(p => kind.phases.find(_.name == p)).exists(!_.controllerActive)) then found += NoController("Auto")
    val rates   = named(obj(s.get("rates"), "simulation.rates"), "simulation.rates", mvRanges.map((n, _) => n -> ValueRange(1e-9, 1e9)))
    // Every MV in each, as in plant_model.actuators: a missing one would read its initial value (AIACE F_0093).
    def complete(o: LinkedHashMap[String, ujson.Value], where: String) =
      kind.mvs.filterNot(d => o.contains(d.name)).foreach(d => found += Malformed(s"no $where.${d.name}"))
      o
    val manual  = named(complete(obj(s.get("manual"), "simulation.manual"), "simulation.manual"), "simulation.manual", mvRanges)
    // Optional: a document written before AIACE F_0089 has none, and resumes as it did.
    val commanded = s.get("commanded").map(c =>
      named(complete(obj(Some(c), "simulation.commanded"), "simulation.commanded"), "simulation.commanded", mvRanges))
    // Optional too (AIACE F_0093): without it every alarm latched at export is reported raised again, as before.
    val raised = s.get("raised").fold(Set.empty[String]) { r =>
      r.arrOpt.map(_.toVector.flatMap(_.strOpt).toSet).getOrElse { found += Malformed("simulation.raised: a list of alarm names"); Set.empty }
    }
    // Optional (AIACE F_0032): format 2 has none - every MV followed the station.
    val manualMvs = s.get("manualMvs").fold(Set.empty[String]) { m =>
      m.arrOpt.map(_.toVector.flatMap(_.strOpt)).filter(ns => ns.size == m.arr.size && ns.forall(n => kind.mvs.exists(_.name == n)))
        .map(_.toSet).getOrElse { found += Malformed("simulation.manualMvs: a list of the plant model's MV names"); Set.empty }
    }
    val cvs     = CvDescriptor.referenceRanges(controller.toVector.flatMap(_._3.cvs))
    val sp      = named(obj(s.get("sp"), "simulation.sp"), "simulation.sp", cvs)
    val offsets = named(obj(s.get("offsets"), "simulation.offsets"), "simulation.offsets", pvRanges)

    obj(obj(doc.get("values"), "values").get("mv"), "values.mv").foreach { (n, v) =>
      if !v.numOpt.exists(x => actuators.get(n).contains(x)) then found += Inconsistent(s"values.mv.$n")
    }

    val failures = found.result()
    (plant, station, mode) match
      case (Some(p), Some(st), Some(m)) if failures.isEmpty =>
        Right(Simulation.resume(kind, p, controller.map(_._3), controller.map(_._1),
          Settings(ts, meas, act, seed, rates.byName), cycle.toLong, phase, st, m, actuators, manual, sp, offsets,
          plantParams, controller.map(_._2.parameters).getOrElse(ParameterSchema.empty),
          controller.map(_._4).getOrElse(ParameterValues.empty), commanded, raised, adaptation, excitation, manualMvs))
      case _ => Left(if failures.isEmpty then Vector(Malformed("incomplete document")) else failures)
