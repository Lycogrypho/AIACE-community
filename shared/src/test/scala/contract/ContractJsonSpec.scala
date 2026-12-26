package it.grypho.scala.aiace
package contract

import org.scalatest.flatspec.AnyFlatSpec
import upickle.default.{read, write, ReadWriter}

/** Everything the server sends the browser survives the trip through JSON (AIACE Q2, AIACE Q24). */
class ContractJsonSpec extends AnyFlatSpec:

  private def roundTrip[A: ReadWriter](a: A): Boolean = read[A](write(a)) == a

  "The shared contract" should "round-trip through JSON" in {
    assert(roundTrip(VariableDescriptor("P1", VariableKind.MV, "%", ValueRange(0, 100), 60, Some(10))))
    assert(roundTrip(VariableDescriptor("FT2", VariableKind.PV, "m3/h", ValueRange(0, 2), 0, None)))
    assert(roundTrip(CvDescriptor("dP", "bar", ValueRange(0, 4), CvKind.UpperLimit, Map("PT1" -> 1.0, "PT2" -> -1.0))))
    assert(roundTrip(CvDescriptor("T", "C", ValueRange(0, 90), CvKind.Within, Map("TT1" -> 1.0))))
    assert(roundTrip(Values.of("FT1" -> 4.0, "FT2" -> 0.5)))
    assert(roundTrip(ParameterValues(Map("Np" -> ParameterValue.Integer(20), "design" -> ParameterValue.Choice("b")))))
    assert(roundTrip(ParameterSchema(Vector(
      ParameterSpec("r", "1", ParameterKind.Real(0, 10), ParameterValue.Real(0.1), "move weight"),
      ParameterSpec("design", "", ParameterKind.Choice(Vector("a", "b")), ParameterValue.Choice("b"), "")))))
    assert(roundTrip(ControllerStatus("controlling", Some(0.02), "", true)))
    assert(roundTrip(Event(EventSource.Controller, "model-rejected", "QP not convex", ujson.Obj("reason" -> "NonConvex"))))
    assert(roundTrip(PhaseDescriptor("Start", Values.of("P1" -> 60, "FCV1" -> 100, "FCV2" -> 0), false)))
    assert(roundTrip(Mode.Hybrid) && roundTrip(Station.Manual))
  }

  it should "write an enum case as its name, readable by people and the DB" in {
    assert(write(VariableKind.MV) == "\"MV\"")
    assert(write(Station.Auto) == "\"Auto\"")
    assert(write(CvKind.Within) == "\"Within\"")
  }
