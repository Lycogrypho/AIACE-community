package it.grypho.scala.aiace
package ui

import contract.*
import protocol.*

/** A run state and cycles shaped like uf-test's, for the client's tests. */
object Fixtures:

  val mvs = Vector(
    VariableDescriptor("P1", VariableKind.MV, "%", ValueRange(0, 100), 60, Some(10)),
    VariableDescriptor("FCV2", VariableKind.MV, "%", ValueRange(0, 100), 0, Some(5)))
  val pvs = Vector(
    VariableDescriptor("FT2", VariableKind.PV, "m3/h", ValueRange(0, 2), 0, None),
    VariableDescriptor("PT1", VariableKind.PV, "bar", ValueRange(0, 4), 0, None))
  val cvs = Vector(CvDescriptor("FT2", "m3/h", ValueRange(0, 2), CvKind.Setpoint, Map("FT2" -> 1.0)))
  val schema = ParameterSchema(Vector(
    ParameterSpec("LpA", "m3/(h*bar)", ParameterKind.Real(0.1, 10), ParameterValue.Real(1), "permeability"),
    ParameterSpec("Np", "", ParameterKind.Integer(10, 50), ParameterValue.Integer(20), "horizon")))

  def runState(station: Station = Station.Manual, cycle: Long = 0): RunState =
    RunState("uf-test", "Ultrafiltration pilot", Some("uf-test.png"), mvs, pvs, cvs,
      Vector(PhaseDescriptor("Start", Values.of("P1" -> 60, "FCV2" -> 0), controllerActive = false),
             PhaseDescriptor("Process", Values.empty, controllerActive = true)),
      schema, schema.defaults, None, cycle, Some("Process"), station, Mode.Control, running = false, None, 1.0, 0L,
      0.0, 0.0, Values.empty, Values.of("P1" -> 60, "FCV2" -> 0), Values.of("P1" -> 60, "FCV2" -> 0), 0,
      recording = false, None, None, Vector(KindChoice("hold", "Hold"), KindChoice("pid", "PID")), schema, schema.defaults, Vector("nominal-day"))

  def cycle(k: Long, alarm: Boolean = false): CycleSample =
    CycleSample(k, (k + 1).toDouble, Values.of("P1" -> 70, "FCV2" -> 50), Values.of("P1" -> 65, "FCV2" -> 25),
      Values.of("P1" -> 65, "FCV2" -> 25), Values.of("FT2" -> 0.5, "PT1" -> 1.0), Values.of("FT2" -> 0.52, "PT1" -> 1.0),
      Values.of("FT2" -> 0.6), Map("membrane_break" -> alarm), None, Values.of("P1" -> 80, "FCV2" -> 90), Vector.empty)

  def message(cycles: Vector[CycleSample], events: Vector[Event] = Vector.empty, skipped: Long = 0, epoch: Long = 0): StreamMessage =
    StreamMessage(cycles, events, running = true, Some(SpeedSetting.PerSecond(10)), 0, skipped, None, epoch)
