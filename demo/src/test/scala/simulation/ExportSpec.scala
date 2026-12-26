package it.grypho.scala.aiace
package simulation

import contract.*
import org.scalatest.flatspec.AnyFlatSpec
import plantmodel.PlantModels

import Command.*
import ExportFailure.*
import Fixtures.*

class ExportSpec extends AnyFlatSpec:

  private val registry = Export.Registry(id => PlantModels.load(id).toOption, _ => None)

  private def running: Simulation =
    val s = command(command(command(simulation(Settings(measurementNoise = 0.02, actuatorNoise = 0.01, seed = 9)),
      EnterPhase("Process")), SetManualMv("FCV2", 80)), SetOffset("PT1", 0.05))
    runCycles(command(s, SetParameter(ParameterTarget.Plant, "LpA", ParameterValue.Real(1.5))), 50)._1

  private def doc(s: Simulation) = Export.document(s, "test")
  private def failures(json: ujson.Value) = Export.restore(json, registry).fold(identity, s => fail(s"restored at ${s.cycle}"))

  "An exported run" should "carry AIACE Q23's sections" in {
    val d = doc(running)
    assert(d("format").num == 3 && d("aiace_version").str == "test")
    assert(d("plant_model")("id").str == "uf-test" && d("plant_model")("phase").str == "Process")
    assert(d("plant_model")("parameters")("LpA").num == 1.5)
    assert(d("controller").isNull)
    // The seed as a string: a JSON number holds 53 bits, a seed 64 (AIACE F_0053).
    assert(d("simulation")("cycle").num == 50 && d("simulation")("seed").str == "9")
  }

  it should "keep any seed exactly, and read a format 1 document's numeric seed (AIACE F_0053)" in {
    for seed <- Vector(9007199254740993L, Long.MaxValue, Long.MinValue) do
      val s = simulation(Settings(seed = seed))
      val back = Export.restore(ujson.read(doc(s).render()), registry).map(_.settings.seed)
      assert(back == Right(seed), seed)
    val old = ujson.copy(doc(running)); old("format") = 1; old("simulation")("seed") = 9
    assert(Export.restore(old, registry).map(_.settings.seed) == Right(9L))
  }

  it should "import into a run that goes on exactly as the original" in {
    val original = running
    val restored = Export.restore(ujson.read(doc(original).render()), registry).fold(f => fail(f.mkString("; ")), identity)
    assert(restored.cycle == original.cycle && restored.phase == original.phase && restored.manual == original.manual)
    assert(runCycles(restored, 30)._2 == runCycles(original, 30)._2)
  }

  it should "carry the two permissions, and read a document without them as allowed (AIACE F_0163)" in {
    val withheld = command(command(running, SetAdaptation(false)), SetExcitation(false))
    val back = Export.restore(ujson.read(doc(withheld).render()), registry).map(s => (s.adaptation, s.excitation))
    assert(back == Right((false, false)), back)
    val old = ujson.copy(doc(withheld)); old("simulation").obj.remove("adaptation"); old("simulation").obj.remove("excitation")
    assert(Export.restore(old, registry).map(s => (s.adaptation, s.excitation)) == Right((true, true)))
    val bad = ujson.copy(doc(withheld)); bad("simulation")("excitation") = "no"
    assert(failures(bad).exists(_.toString.contains("simulation.excitation")))
  }

  it should "carry the MVs in manual, read format 2 as none, and refuse an MV it does not have (AIACE F_0032)" in {
    val held = command(running, SetMvStation("FCV1", Station.Manual))
    val d    = doc(held)
    assert(d("simulation")("manualMvs").arr.map(_.str).toVector == Vector("FCV1"))
    assert(Export.restore(ujson.read(d.render()), registry).map(_.manualMvs) == Right(Set("FCV1")))
    val two = ujson.copy(d); two("format") = 2; two("simulation").obj.remove("manualMvs")
    assert(Export.restore(two, registry).map(_.manualMvs) == Right(Set.empty[String]))
    val bad = ujson.copy(d); bad("simulation")("manualMvs") = ujson.Arr("XV9")
    assert(failures(bad).exists(_.toString.contains("simulation.manualMvs")))
  }

  it should "not report again an alarm raised before the export (AIACE F_0093)" in {
    // The pump full, the retentate valve nearly shut, the permeate valve open, a low break threshold: the membrane
    // breaks and the alarm latches.
    val s0 = Vector(SetManualMv("P1", 100), SetManualMv("FCV1", 5), SetManualMv("FCV2", 100),
                    SetParameter(ParameterTarget.Plant, "dP_break", ParameterValue.Real(0.5)))
      .foldLeft(command(simulation(), EnterPhase("Process")))(command)
    val (original, cycles) = runCycles(s0, 40)
    assert(cycles.flatMap(_.events).exists(_.kind == "alarm"), "the test needs the alarm raised")
    val restored = Export.restore(ujson.read(doc(original).render()), registry).fold(f => fail(f.mkString("; ")), identity)
    assert(runCycles(restored, 5)._2 == runCycles(original, 5)._2)
  }

  "An import" should "refuse a commanded or manual set leaving out an MV, and a cycle that is not whole (AIACE F_0093)" in {
    def without(section: String) = { val d = ujson.copy(doc(running)); d("simulation")(section).obj.remove("FCV2"); d }
    assert(failures(without("commanded")).contains(Malformed("no simulation.commanded.FCV2")))
    assert(failures(without("manual")).contains(Malformed("no simulation.manual.FCV2")))
    val fractional = ujson.copy(doc(running)); fractional("simulation")("cycle") = 50.5
    assert(failures(fractional).exists(_.toString.contains("simulation.cycle")))
  }

  it should "refuse a cycle so large that the noise's draw index would overflow (AIACE F_0131)" in {
    val huge = ujson.copy(doc(running)); huge("simulation")("cycle") = 1e15
    assert(failures(huge).exists(_.toString.contains("simulation.cycle")))
  }

  it should "refuse an unknown format or plant model" in {
    val d = doc(running)
    assert(failures({ val c = ujson.copy(d); c("format") = 4; c }) == Vector(UnsupportedFormat(4)))
    assert(failures({ val c = ujson.copy(d); c("plant_model")("id") = "nope"; c }) == Vector(UnknownPlantModel("nope")))
  }

  it should "refuse a value outside its range, or redundant values that disagree with the state" in {
    val outside = ujson.copy(doc(running)); outside("plant_model")("actuators")("FCV2") = 120
    assert(failures(outside).exists { case OutOfRange("plant_model.actuators.FCV2", 120, _) => true; case _ => false })
    val disagree = ujson.copy(doc(running)); disagree("values")("mv")("FCV2") = 10
    assert(failures(disagree).contains(Inconsistent("values.mv.FCV2")))
  }

  it should "refuse a phase, a PV or a station the run cannot have, and report every fault at once" in {
    val d = ujson.copy(doc(running))
    d("plant_model")("phase") = "Wash"
    d("simulation")("offsets")("FCV9") = 1
    d("simulation")("station") = "Auto"
    val fs = failures(d)
    assert(fs.contains(UnknownName("plant_model.phase", "Wash")), fs)
    assert(fs.contains(UnknownName("simulation.offsets", "FCV9")), fs)
    assert(fs.contains(NoController("Auto")), fs)
  }

  it should "refuse a plant model snapshot its kind refuses, and a controller kind it does not know" in {
    val snap = ujson.copy(doc(running)); snap("plant_model")("snapshot")("format") = 99
    assert(failures(snap).exists(_.isInstanceOf[PlantRefused]))
    val ctl = ujson.copy(doc(running)); ctl("controller") = ujson.Obj("id" -> "neural", "parameters" -> ujson.Obj(), "snapshot" -> ujson.Null)
    assert(failures(ctl).contains(UnknownController("neural")))
  }

  it should "refuse what is not a document" in {
    assert(Export.restore(ujson.Str("no"), registry).left.exists(_.exists(_.isInstanceOf[Malformed])))
  }
