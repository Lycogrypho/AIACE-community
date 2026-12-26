package it.grypho.scala.aiace
package contract

import org.scalatest.flatspec.AnyFlatSpec

class ParameterSchemaSpec extends AnyFlatSpec:

  private val np    = ParameterSpec("n", "cycles", ParameterKind.Integer(10, 50), ParameterValue.Integer(20), "a window")
  private val r     = ParameterSpec("r", "1", ParameterKind.Real(0, 10), ParameterValue.Real(0.1), "a weight")
  private val soft  = ParameterSpec("soft", "", ParameterKind.Flag, ParameterValue.Flag(true), "a bound is soft")
  private val vrnt  = ParameterSpec("variant", "", ParameterKind.Choice(Vector("a", "b")), ParameterValue.Choice("b"), "a variant")
  private val schema = ParameterSchema(Vector(np, r, soft, vrnt))

  "A schema" should "fill every missing value with its default" in {
    val partial = ParameterValues(Map("n" -> ParameterValue.Integer(30)))
    val full    = schema.validate(partial)
    assert(full.map(_.integer("n")) == Right(Some(30L)))
    assert(full.map(_.real("r")) == Right(Some(0.1)))
    assert(full.map(_.flag("soft")) == Right(Some(true)))
    assert(full.map(_.choice("variant")) == Right(Some("b")))
    assert(schema.validate(ParameterValues.empty) == Right(schema.defaults))
  }

  it should "report every failure at once, not only the first" in {
    val bad = ParameterValues(Map(
      "n"      -> ParameterValue.Integer(99),
      "r"      -> ParameterValue.Flag(false),
      "variant" -> ParameterValue.Choice("c"),
      "ghost"  -> ParameterValue.Real(1)))
    assert(schema.validate(bad).left.map(_.toSet) == Left(Set(
      ParameterFailure.OutOfRange("n", 99, 10, 50),
      ParameterFailure.WrongKind("r", "Real"),
      ParameterFailure.NotAnOption("variant", "c", Vector("a", "b")),
      ParameterFailure.Unknown("ghost"))))
  }

  it should "refuse a real outside its range and a non-finite one" in {
    assert(schema.validate(ParameterValues(Map("r" -> ParameterValue.Real(11)))) ==
             Left(Vector(ParameterFailure.OutOfRange("r", 11, 0, 10))))
    assert(schema.validate(ParameterValues(Map("r" -> ParameterValue.Real(Double.NaN)))).isLeft)
  }

  "A schema under construction" should "refuse duplicate names and defaults its kinds reject" in {
    assert(ParameterSchema.checked(Vector(np, np)) == Left(Vector(ParameterFailure.Duplicate("n"))))
    assert(ParameterSchema.checked(Vector(np.copy(default = ParameterValue.Integer(5)))) ==
             Left(Vector(ParameterFailure.InvalidDefault("n"))))
    assert(ParameterSchema.checked(Vector(np, r, soft, vrnt)) == Right(schema))
  }

  "A parameter" should "be engineered and the kind's by default, and name its member's template (AIACE F_0165)" in {
    assert(np.parameterClass == ParameterClass.Engineered && np.scope == ParameterScope.Kind && np.template == "n")
    val w = r.copy(name = "w_FT2").tuned.per(ParameterScope.Cv("FT2"))
    assert(w.parameterClass == ParameterClass.Tuned && w.template == "w_<cv>")
    assert(r.copy(name = "r_P1").per(ParameterScope.Mv("P1")).template == "r_<mv>")
    assert(ParameterClass.values.toVector.map(_.label) == Vector("engineered", "tuned", "learnt"))
  }

  it should "write its class and scope only when not the default, so older JSON reads as before" in {
    import upickle.default.{read, write}
    val plain = write(np)
    assert(!plain.contains("parameterClass") && !plain.contains("scope"))
    assert(read[ParameterSpec](plain) == np)
    val w = r.copy(name = "w_FT2").tuned.per(ParameterScope.Cv("FT2"))
    assert(write(w).contains("parameterClass") && read[ParameterSpec](write(w)) == w)
  }
