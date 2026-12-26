package it.grypho.scala.aiace
package contract

import org.scalatest.flatspec.AnyFlatSpec

class EventKindSpec extends AnyFlatSpec:

  "An event kind" should "have a wire name of its own, read back to itself (AIACE F_0142)" in {
    val wires = EventKind.values.toVector.map(_.wire)
    assert(wires.distinct.size == wires.size)
    assert(EventKind.values.forall(k => EventKind.of(k.wire).contains(k)))
    assert(EventKind.of("no-such-kind").isEmpty)
  }

  it should "keep the wire names the database, the exports and the page already hold" in {
    assert(EventKind.ModelIdentified.wire == "model-identified" && EventKind.Refused.wire == "refused")
    assert(EventKind.AutotuneStarted.wire == "autotune-started" && EventKind.Scenario.wire == "scenario")
  }

  "An event" should "be made of a kind and compared with one" in {
    val e = Event.of(EventSource.Controller, EventKind.ModelSwapped, "swapped")
    assert(e.kind == "model-swapped" && e.detail.isNull)
    assert(e.is(EventKind.ModelSwapped) && !e.is(EventKind.ModelKept))
  }
