package it.grypho.scala.aiace
package ui

import contract.*
import org.scalatest.flatspec.AnyFlatSpec
import protocol.*

import Fixtures.*

class CommandsSpec extends AnyFlatSpec:

  "An operator MV" should "be a number inside the MV's range" in {
    assert(Commands.manualMv(runState(), "FCV2", " 80 ") == Right(ClientCommand.SetManualMv("FCV2", 80)))
    assert(Commands.manualMv(runState(), "FCV2", "120").left.exists(_.contains("0")))
    assert(Commands.manualMv(runState(), "FCV2", "abc").isLeft)
    assert(Commands.manualMv(runState(), "FCV9", "1").isLeft)
    // An MV's station toggles (AIACE F_0032).
    assert(Commands.mvStation(runState(), "FCV2") == ClientCommand.SetMvStation("FCV2", Station.Manual))
    assert(Commands.mvStation(runState().copy(manualMvs = Vector("FCV2")), "FCV2") == ClientCommand.SetMvStation("FCV2", Station.Auto))
  }

  "A setpoint" should "be a number inside its CV's range" in {
    assert(Commands.setpoint(runState(), "FT2", "0.6") == Right(ClientCommand.SetSetpoint("FT2", 0.6)))
    assert(Commands.setpoint(runState(), "FT2", "3").isLeft)
  }

  "The setpoints edited" should "go as one command, every mistake said, empty fields left out (AIACE F_0150)" in {
    val two = runState().copy(cvs = cvs :+ CvDescriptor("PT1", "bar", ValueRange(0, 4), CvKind.UpperLimit, Map("PT1" -> 1.0)))
    assert(Commands.setpoints(two, Map("FT2" -> "0.6", "PT1" -> " ")) == Right(ClientCommand.SetSetpoints(Map("FT2" -> 0.6))))
    assert(Commands.setpoints(two, Map("FT2" -> "0.6", "PT1" -> "2")) == Right(ClientCommand.SetSetpoints(Map("FT2" -> 0.6, "PT1" -> 2.0))))
    val wrong = Commands.setpoints(two, Map("FT2" -> "3", "PT1" -> "abc"))
    assert(wrong.left.exists(w => w.contains("FT2") && w.contains("PT1")), wrong)
    assert(Commands.setpoints(two, Map("FT2" -> "")).isLeft)
  }

  it should "name a within CV's limits by their references, each checked against the CV's range (AIACE F_0162)" in {
    val band = runState().copy(cvs = Vector(CvDescriptor("FT2", "m3/h", ValueRange(0, 2), CvKind.Within, Map("FT2" -> 1.0))))
    assert(Commands.setpoints(band, Map("FT2.lower" -> "0.4", "FT2.upper" -> "0.6")) ==
      Right(ClientCommand.SetSetpoints(Map("FT2.lower" -> 0.4, "FT2.upper" -> 0.6))))
    assert(Commands.setpoint(band, "FT2.upper", "0.6") == Right(ClientCommand.SetSetpoint("FT2.upper", 0.6)))
    assert(Commands.setpoint(band, "FT2.upper", "3").isLeft)
    assert(Commands.setpoint(band, "FT2", "0.5").isLeft, "a band has no setpoint under the CV's own name")
  }

  "The noise levels" should "be entered in % of range and sent as fractions" in {
    assert(Commands.noise("2", "1") == Right(ClientCommand.SetNoise(0.02, 0.01)))
    assert(Commands.noise("60", "0").isLeft && Commands.noise("-1", "0").isLeft)
  }

  "The speed" should "be cycles per second, or unthrottled" in {
    assert(Commands.run("10") == Right(ClientCommand.Run(SpeedSetting.PerSecond(10))))
    assert(Commands.run("max") == Right(ClientCommand.Run(SpeedSetting.Unthrottled)))
    assert(Commands.run("0").isLeft)
  }

  "A parameter" should "take the kind of its specification, inside its bounds" in {
    assert(Commands.parameter(schema, "plant", "LpA", "2") == Right(ClientCommand.SetParameter("plant", "LpA", ParameterValue.Real(2))))
    assert(Commands.parameter(schema, "plant", "Np", "30") == Right(ClientCommand.SetParameter("plant", "Np", ParameterValue.Integer(30))))
    assert(Commands.parameter(schema, "plant", "Np", "30.5").isLeft)
    assert(Commands.parameter(schema, "plant", "LpA", "20").isLeft)
  }

  "A reset" should "take a positive Ts and a whole seed" in {
    assert(Commands.reset("uf-test", "0.5", "7", Some("pid")) == Right(ClientCommand.Reset("uf-test", 0.5, 7, Some("pid"))))
    assert(Commands.reset("uf-test", "0", "7", None).isLeft && Commands.reset("uf-test", "1", "x", None).isLeft)
  }

  "The scenario chosen under Play" should "be a shipped one or one of the library, kept apart (AIACE F_0153)" in {
    assert(Commands.play("step-ft2").contains(ClientCommand.PlayScenario("step-ft2")))
    assert(Commands.play(Commands.libraryChoice("step-ft2")).contains(ClientCommand.PlayLibraryScenario("step-ft2")))
    assert(Commands.play("").isEmpty && Commands.play(Commands.LibraryPrefix).isEmpty)
    assert(Commands.libraryName("step-ft2").isEmpty && Commands.libraryName("library:mine").contains("mine"))
  }

  "A refusal from the server" should "read as its reason" in {
    assert(Commands.reason("""{"error": "OutOfRange(FCV2,120.0,ValueRange(0.0,100.0))"}""") == "OutOfRange(FCV2,120.0,ValueRange(0.0,100.0))")
    assert(Commands.reason("not json") == "not json")
  }
