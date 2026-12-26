package it.grypho.scala.aiace
package plantmodel

import http.Session
import org.scalatest.flatspec.AnyFlatSpec

class PlantModelRegistrySpec extends AnyFlatSpec:

  // A plug-in's plant model: uf-test's document under another id, its diagram the plug-in's own (AIACE F_0201).
  private final class Twin extends PlantModelProvider:
    def ids: Vector[String] = Vector("uf-twin")
    def load(id: String): Either[Vector[LoadFailure], PlantModelKind] =
      if id != "uf-twin" then Left(Vector(LoadFailure.Malformed(s"no $id")))
      else PlantModels.text("uf-test").flatMap { t =>
        val doc = ujson.read(t)
        doc("id") = "uf-twin"
        doc("diagram") = "twin.svg"
        EquationKind.load(doc.render())
      }
    def diagram(name: String): Option[Array[Byte]] = Option.when(name == "twin.svg")("<svg/>".getBytes("UTF-8"))

  private val withTwin = PlantModelRegistry.of(Vector(BuiltInPlantModels(), Twin())).fold(fail(_), identity)

  "The plant-model registry" should "hold the built-in plant models, their diagrams beside them (AIACE F_0201)" in {
    val installed = PlantModelRegistry.installed
    assert(installed.ids == PlantModels.ids)
    assert(installed.load("uf-test").map(_.id) == Right("uf-test"))
    assert(installed.diagram("uf-test", "uf-test.svg").exists(_.nonEmpty))
    assert(installed.diagram("uf-test", "../scenario/nominal-day.json").isEmpty)
    assert(installed.load("uf-twin").isLeft)
  }

  it should "refuse a plant model two providers offer" in {
    val twice = PlantModelRegistry.of(Vector(Twin(), Twin()))
    assert(twice.left.exists(_.contains("uf-twin offered twice")), twice)
  }

  it should "run a plug-in's plant model: the page lists it, serves its diagram, and a run of it restores (AIACE F_0201)" in {
    val s = Session.open("uf-twin", plantModels = withTwin).fold(e => fail(e), identity)
    try
      val state = s.state.fold(e => fail(e), identity)
      assert(state.plantModels == Vector("uf-test", "uf-twin") && state.plantModel == "uf-twin")
      assert(s.diagram.map((bytes, _) => String(bytes, "UTF-8")).contains("<svg/>"))
      val doc = s.exportDocument.fold(e => fail(e), identity)
      val other = Session.open("uf-test", plantModels = withTwin).fold(e => fail(e), identity)
      try
        assert(other.importDocument(doc) == Right(()))
        assert(other.state.map(_.plantModel) == Right("uf-twin"))
      finally other.close()
      val plain = Session.open("uf-test").fold(e => fail(e), identity)
      try
        assert(plain.importDocument(doc).isLeft)
        assert(plain.state.map(_.plantModels) == Right(Vector("uf-test")))
      finally plain.close()
    finally s.close()
  }
