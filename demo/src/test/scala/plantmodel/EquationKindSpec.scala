package it.grypho.scala.aiace
package plantmodel

import org.scalatest.flatspec.AnyFlatSpec

import LoadFailure.*

/** The loader's refusals (AIACE DesignNotes Q20): a document is refused as a whole, with every fault named. */
class EquationKindSpec extends AnyFlatSpec:

  private val text = PlantModels.text("uf-test").fold(f => fail(f.mkString), identity)

  private def edited(pairs: (String, String)*) =
    pairs.foldLeft(text) { case (t, (from, to)) =>
      assert(t.contains(from), s"fixture: '$from' not in uf-test.json")
      t.replace(from, to)
    }

  private def failures(json: String): Vector[LoadFailure] =
    EquationKind.load(json).fold(identity, k => fail(s"loaded ${k.id}"))

  "The loader" should "load uf-test" in {
    assert(EquationKind.load(text).isRight, EquationKind.load(text))
  }

  it should "give an MV its dead-band and Learn band, and refuse a band outside its range (AIACE F_0164)" in {
    val banded = edited("\"initial\": 0,   \"rate\": 5 }" -> "\"initial\": 0,   \"rate\": 5, \"deadBand\": 0.5, \"learnBand\": [70, 95] }")
    val fcv2   = EquationKind.load(banded).toOption.flatMap(_.mvs.find(_.name == "FCV2"))
    assert(fcv2.exists(d => d.deadBand == 0.5 && d.learnBand.contains(contract.ValueRange(70, 95))), fcv2)
    val outside = edited("\"initial\": 0,   \"rate\": 5 }" -> "\"initial\": 0,   \"rate\": 5, \"learnBand\": [70, 120] }")
    assert(failures(outside).exists {
      case Descriptor(contract.DescriptorFailure.InvalidLearnBand("FCV2", _)) => true
      case _                                                                  => false
    })
  }

  it should "name a function Leonardo's grammar does not have, such as sqrt" in {
    assert(failures(edited("(abs(P1p) + eps)^0.5" -> "sqrt(abs(P1p) + eps)")) == Vector(UnknownName("algebra Q_r", "sqrt")))
  }

  it should "refuse an algebra entry that uses a later one" in {
    assert(failures(edited("\"H / ((abs(H) + eps) * (b + k_ch))^0.5\"" -> "\"Q_m + 1\"")) ==
      Vector(ForwardReference("algebra Q_f", "Q_m")))
  }

  it should "refuse an expression that does not parse" in {
    assert(failures(edited("\"FT1_t\" }" -> "\"FT1_t * (\" }")).exists {
      case ParseError("pv FT1", _, _) => true
      case _                          => false
    })
  }

  it should "refuse an unknown key rather than ignore it, naming it" in {
    assert(failures(edited("\"derivative\": \"accel" -> "\"derivate\": \"accel")).exists {
      case Malformed(detail) => detail.contains("derivate")
      case _                 => false
    })
  }

  it should "refuse a reserved word as a name, and a name used twice" in {
    assert(failures(edited("\"name\": \"eps\"" -> "\"name\": \"max\"")).contains(NotAVariableName("max")))
    assert(failures(edited("\"name\": \"FT1\"" -> "\"name\": \"FT2\"")).contains(DuplicateName("FT2")))
  }

  it should "refuse an alarm that is not a comparison, and an effect on no parameter" in {
    assert(failures(edited("\"P1p - P2p > dP_break\"" -> "\"P1p - P2p\"")) == Vector(NotAComparison("membrane_break", "P1p - P2p")))
    assert(failures(edited("\"parameter\": \"damage\"" -> "\"parameter\": \"harm\"")) ==
      Vector(UnknownParameter("alarm membrane_break", "harm")))
  }

  it should "refuse a phase that presets no MV or one outside its range" in {
    assert(failures(edited("\"FCV2\": 0 }" -> "\"FCV3\": 0 }")).contains(UnknownMv("Start", "FCV3")))
    assert(failures(edited("\"FCV2\": 0 }" -> "\"FCV2\": 120 }")).contains(PresetOutOfRange("Start", "FCV2", 120.0)))
  }

  it should "refuse another format, and report every fault of a document at once" in {
    assert(failures(edited("\"format\": 1" -> "\"format\": 2")).contains(UnsupportedFormat(2)))
    val two = failures(edited("(abs(P1p) + eps)^0.5" -> "sqrt(abs(P1p) + eps)", "\"FCV2\": 0 }" -> "\"FCV3\": 0 }"))
    assert(two.contains(UnknownName("algebra Q_r", "sqrt")) && two.contains(UnknownMv("Start", "FCV3")), two)
  }

  "PlantModels" should "name exactly the built-in plant models, and refuse an unknown one" in {
    assert(PlantModels.ids == Vector("uf-test"))
    assert(PlantModels.load("nope").isLeft)
  }
