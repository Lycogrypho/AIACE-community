package it.grypho.scala.aiace
package protocol

import contract.*
import org.scalatest.flatspec.AnyFlatSpec
import upickle.default.{read, write}

class ProtocolSpec extends AnyFlatSpec:

  private val mv  = VariableDescriptor("FCV2", VariableKind.MV, "%", ValueRange(0, 100), 0, Some(5))
  private val pv  = VariableDescriptor("FT2", VariableKind.PV, "m3/h", ValueRange(0, 2), 0, None)
  private val ev  = Event(EventSource.User, "phase", "Process", ujson.Str("Process"))
  private val sample = CycleSample(3, 4.0, Values.of("FCV2" -> 80), Values.of("FCV2" -> 15), Values.of("FCV2" -> 15.2),
    Values.of("FT2" -> 0.1), Values.of("FT2" -> 0.12), Values.of("FT2" -> 0.5), Map("membrane_break" -> false),
    Some(ControllerStatus("controlling", Some(0.02), "", ready = true)), Values.empty, Vector(ev))

  "Every client command" should "survive a JSON round trip" in {
    val all = Vector[ClientCommand](
      ClientCommand.Run(SpeedSetting.PerSecond(10)), ClientCommand.Run(SpeedSetting.Unthrottled), ClientCommand.Pause,
      ClientCommand.Step, ClientCommand.Reset("uf-test", 1.0, 42L, Some("pid")), ClientCommand.Reset("uf-test", 1.0, 42L, None), ClientCommand.SetStation(Station.Auto),
      ClientCommand.SetMode(Mode.Learn), ClientCommand.SetSetpoint("FT2", 0.6), ClientCommand.SetManualMv("FCV2", 80),
      ClientCommand.EnterPhase("Process"), ClientCommand.SetNoise(0.02, 0.01), ClientCommand.SetOffset("FT2", -0.05),
      ClientCommand.SetParameter("plant", "accel", ParameterValue.Real(4)), ClientCommand.SetRecording(true), ClientCommand.PlayScenario("nominal-day"),
      ClientCommand.PlayLibraryScenario("mine"), ClientCommand.DeleteLibraryScenario("mine"))
    all.foreach(c => assert(read[ClientCommand](write(c)) == c, c))
  }

  "A stream message" should "survive a JSON round trip, samples and events included" in {
    val m = StreamMessage(Vector(sample), Vector(ev), running = true, Some(SpeedSetting.PerSecond(10)), 2, 5, None)
    assert(read[StreamMessage](write(m)) == m)
  }

  "A run state" should "survive a JSON round trip" in {
    val s = RunState("uf-test", "Ultrafiltration pilot", Some("uf-test.png"), Vector(mv), Vector(pv), Vector.empty,
      Vector(PhaseDescriptor("Start", Values.of("FCV2" -> 0), controllerActive = false)), ParameterSchema.empty,
      ParameterValues.empty, None, 12, Some("Start"), Station.Manual, Mode.Control, running = false, None, 1.0, 42L,
      0.02, 0.0, Values.empty, Values.of("FCV2" -> 0), Values.of("FCV2" -> 0), 0, recording = true, Some(3L),
      Some("Sqlite aiace.sqlite"), Vector(KindChoice("pid", "PID")), ParameterSchema.empty, ParameterValues.empty, Vector("nominal-day"),
      library = Vector(LibraryScenario("mine", None), LibraryScenario("old", Some("event 1: no sp named XX"))))
    assert(read[RunState](write(s)) == s)
    assert(read[RunState](write(s.copy(library = Vector.empty)).replace(",\"library\":[]", "")).library.isEmpty,
           "a state written before the library existed reads with an empty library")
  }
