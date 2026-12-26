package it.grypho.scala.aiace
package controller
package configuration

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

import EntryFixtures.*

class ConfigurationSpec extends AnyFlatSpec:

  "An entry" should "be read with its members, roles and parameters" in {
    val e = read(entry("pid", """{"shift_cycles": 30}"""))
    assert(e.cvs.map(cv => (cv.alias, cv.kind)) == Vector(("FT2", CvKind.Setpoint), ("dP", CvKind.UpperLimit)))
    assert(e.outputs.map(_.alias) == Vector("P1", "FCV2") && e.ts == 2 && e.parameters.keySet == Set("shift_cycles"))
    assert(e.identity.isEmpty && e.addresses.isEmpty)
  }

  it should "be refused with every failure at once, an unknown key among them" in {
    val bad = ujson.read("""{"name": "", "kind": "pid", "kindVersion": 1.5, "ts": -1, "inputs": [{"alias": "PT1", "role": "guess", "unit": "bar"}],
                           |"cvs": [{"alias": "x", "role": "aim", "unit": "", "terms": {}}], "outputs": [], "colour": "red"}""".stripMargin)
    val found = messages(Entry.read("c", bad))
    Seq("c.colour: no such key", "c.name: a text expected", "c.kindVersion: a whole number expected", "c.ts: not above 0",
        "c.inputs[0].role", "c.cvs[0].role", "c.cvs[0].terms: no term").foreach(m => assert(found.exists(_.startsWith(m)), (m, found)))
  }

  "A PID entry" should "configure its loops, overrides and valve positions from its configuration parameters" in {
    val c = Configure.kind("c", read(entry("pid", """{"loop_FT2": "FCV2", "override_dP": "P1", "position_P1": "FCV2",
                                                    |"position_target_P1": 85, "vp_time_FCV2": 60}""".stripMargin)), set)
      .fold(fs => fail(fs.map(_.message).mkString("; ")), identity)
    c.kind match
      case pid.PidKind(config) =>
        assert(config.loops == Vector(pid.PidLoop("FT2", "FCV2")) && config.overrides == Vector(pid.PidOverride("dP", "P1")))
        assert(config.valvePositions == Vector(pid.ValvePosition("P1", "FCV2", 85.0)))
      case other => fail(s"not a PID: $other")
    assert(c.values.real("vp_time_FCV2").contains(60.0))
  }

  "A PID entry" should "be refused when its structure cannot run, or a position has no target" in {
    val found = messages(Configure.kind("c", read(entry("pid", """{"loop_FT2": "FCV2", "loop_dP": "FCV2", "position_FCV2": "P1"}""")), set))
    assert(found.exists(_.contains("position_FCV2 needs its target")), found)
    val structure = messages(Configure.kind("c", read(entry("pid", """{"loop_FT2": "FCV2", "loop_dP": "FCV2"}""")), set))
    assert(structure.exists(_.contains("not a setpoint CV")) && structure.exists(_.contains("driven by two loops")), structure)
    assert(messages(Configure.kind("c", read(entry("pid", """{"loop_FT2": "X"}""")), set)).exists(_.contains("one of the outputs")))
  }

  "An entry's members" should "be refused together: an unknown kind, a term on no input, a CV without a range" in {
    val e = read(entry("pid", cvs = """[{"alias": "FT2", "role": "setpoint", "unit": "m3/h", "terms": {"FT3": 1}}]"""))
    val found = messages(Configure.kind("c", e.copy(kind = "neural"), ParameterSet(Map.empty)))
    Seq("no kind neural", "FT3 is no input", "no range in the parameter set").foreach(m => assert(found.exists(_.contains(m)), (m, found)))
    assert(messages(Configure.kind("c", e.copy(outputs = e.outputs :+ Output("PT1", "bar")), set)).exists(_.contains("PT1 is an input too")))
  }

  "An entry's kind" should "be refused when its provider is not installed, read when it is (AIACE F_0201, AIACE F_0203)" in {
    val e = read(entry("pid", """{"loop_FT2": "FCV2", "override_dP": "P1"}"""))
    assert(messages(Configure.kind("c", e, set, kinds = ControllerKinds.installed.without("pid"))).exists(_.contains("no kind pid")))
    assert(Configure.kind("c", e, set, kinds = ControllerKinds.installed.without("hold")).isRight)
  }

  "A PID entry's parameters" should "be refused with every failure: unknown, mistyped, out of range, own fields (AIACE F_0203)" in {
    val found = messages(Configure.kind("c", read(entry("pid", """{"nope": 1, "shift_cycles": "many", "derivative_n": 0, "ts": 3,
                                                                |"loop_FT2": "FCV2"}""".stripMargin)), set))
    Seq("Unknown(nope)", "WrongKind(shift_cycles", "OutOfRange(derivative_n", "ts is the entry's own field")
      .foreach(m => assert(found.exists(_.contains(m)), (m, found)))
  }

  "An entry" should "be refused when its kind's version, a CV's role or a hypothesis is not one the kind reads (AIACE F_0203)" in {
    val found = messages(Configure.kind("c", read(entry("hold", extra = """"hypothesis": "h",""")).copy(kindVersion = 2), set,
                                        _ => Right("{}")))
    // Without a pro kind installed none carries a hypothesis, and the refusal says so (AIACE F_0203).
    Seq("hold version 2", "hold accepts no setpoint CV", "hold accepts no upper CV", "hold carries no hypothesis")
      .foreach(m => assert(found.exists(_.contains(m)), (m, found)))
  }

  "uf-test's controllers' file" should "configure its PID entry with its parameter set (AIACE F_0203)" in {
    val text = Option(getClass.getResourceAsStream(app.Controllers.File)).map(in => String(in.readAllBytes(), "UTF-8"))
      .getOrElse(fail("no controllers' file"))
    val (e, s) = ConfigurationFile.read(text).toOption
      .flatMap(_.collectFirst { case ConfigurationFile.Read(e, Some(s)) if e.kind == "pid" => (e, s) })
      .getOrElse(fail("no PID entry"))
    val c = Configure.kind("c", e, s).fold(fs => fail(fs.map(_.message).mkString("; ")), identity)
    c.kind match
      case pid.PidKind(config) =>
        assert(config.loops.toSet == Set(pid.PidLoop("FT2", "FCV2"), pid.PidLoop("FT1", "FCV1")))
        assert(config.overrides == Vector(pid.PidOverride("dP", "P1")) && config.valvePositions == Vector(pid.ValvePosition("P1", "FCV2", 85.0)))
        assert(config.cvs.map(_.name) == Vector("FT2", "FT1", "dP"))
      case other => fail(s"not a PID: $other")
    assert(c.values.real("ts").contains(1.0))
  }

  "A file" should "be refused before its entries when its contract version is not read" in {
    assert(ConfigurationFile.read("""{"contract": "1.1", "controllers": 7}""") == Left(Vector(ConfigurationFailure.Version("1.1"))))
    assert(ConfigurationFile.read("""{"contract": "2.9", "controllers": 7}""") == Left(Vector(ConfigurationFailure.Version("2.9"))))
    assert(FileFormat.reads("2.0") && FileFormat.reads("2.1") && FileFormat.reads("2.2") && FileFormat.reads("2.3") &&
           FileFormat.reads("2.4") && FileFormat.reads(FileFormat.Version) &&
           !FileFormat.reads("2.5") &&
           !FileFormat.reads("1.0") &&
           !FileFormat.reads("2"))
    assert(ConfigurationFile.read("not json").left.exists(_.exists(_.message.contains("not a JSON object"))))
    assert(FileFormat.major("1.0").contains(1) && FileFormat.major("1").isEmpty && FileFormat.Major == 2)
  }
