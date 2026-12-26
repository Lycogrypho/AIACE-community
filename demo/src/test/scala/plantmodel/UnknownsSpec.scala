package it.grypho.scala.aiace
package plantmodel

import contract.*
import org.scalatest.flatspec.AnyFlatSpec

import LoadFailure.*

/** A plant model's algebraic unknowns (AIACE F_0037): solved each evaluation with Leonardo's `nsolve`, warm-started. */
class UnknownsSpec extends AnyFlatSpec:

  // p is the positive root of p^2 = u; x follows p with a time constant of 1 s; q splits u with p's half (q = u - p).
  private val toy =
    """{
      |  "format": 1, "id": "toy", "name": "Toy",
      |  "parameters": [ { "name": "k", "default": 1, "min": 0.1, "max": 10 } ],
      |  "mvs": [ { "name": "u", "range": [-10, 10], "initial": 4, "rate": 100 } ],
      |  "states": [ { "name": "x", "initial": 0, "derivative": "(p - x) / k" } ],
      |  "unknowns": [ { "name": "p", "initial": 1, "residual": "p^2 - u" },
      |                { "name": "q", "initial": 0, "residual": "u - s - q" } ],
      |  "algebra": [ { "name": "s", "expr": "p" } ],
      |  "pvs": [ { "name": "X", "range": [0, 5], "expr": "x" }, { "name": "P", "range": [0, 5], "expr": "p" },
      |           { "name": "Q", "range": [0, 5], "expr": "q" } ],
      |  "integration": { "method": "RK4", "substeps": 20 }
      |}""".stripMargin

  private def kind(json: String = toy) = EquationKind.load(json).fold(f => fail(f.mkString("; ")), identity)
  private def model(json: String = toy) =
    kind(json).instantiate(ParameterValues.empty).fold(f => fail(f.toString), identity)
  private def step(m: PlantModel, u: Double) = m.step(Values(Map("u" -> u)), 1.0)

  "A plant model's integration" should "step no longer than its maxStep, and refuse a cycle of too many steps (F_0019)" in {
    def integrated(i: String) = toy.replace(""""integration": { "method": "RK4", "substeps": 20 }""", s""""integration": $i""")
    val bounded = model(integrated("""{ "method": "RK4", "substeps": 1, "maxStep": 0.5 }"""))
    val s = bounded.step(Values(Map("u" -> 4.0)), 10.0).fold(f => fail(f.toString), identity)
    // x from 0 towards p = 2 with a time constant of 1 s; one step of 10 s would multiply its error by about 291.
    assert(math.abs(s.pv.get("X").getOrElse(Double.NaN) - 2 * (1 - math.exp(-10))) < 1e-3, s.pv)
    val tooMany = model(integrated("""{ "method": "RK4", "substeps": 1, "maxStep": 1e-6 }""")).step(Values(Map("u" -> 4.0)), 2.0)
    assert(tooMany == Left(StepFailure.InvalidTimeStep(2.0)), tooMany)
    val refused = EquationKind.load(integrated("""{ "method": "RK4", "substeps": 1, "maxStep": 0 }"""))
    assert(refused.left.exists(_.exists { case Integration(d) => d.contains("maxStep"); case _ => false }), refused)
  }

  "A plant model's unknowns" should "be solved at the start, so a PV's initial value is the root's" in {
    val pvs = kind().pvs.map(v => v.name -> v.initial).toMap
    assert(math.abs(pvs("P") - 2) < 1e-9 && math.abs(pvs("Q") - 2) < 1e-9, pvs)
  }

  it should "be solved at every evaluation, the states integrated over them" in {
    def pv(s: PlantStep, n: String) = s.pv.get(n).getOrElse(Double.NaN)
    val s = step(model(), 4).fold(f => fail(f.toString), identity)
    assert(math.abs(pv(s, "X") - 2 * (1 - math.exp(-1))) < 1e-6, s.pv)
    val t = step(s.next, 9).fold(f => fail(f.toString), identity)
    assert(math.abs(pv(t, "P") - 3) < 1e-9 && math.abs(pv(t, "Q") - 6) < 1e-9, t.pv)
  }

  it should "fail the step when the system has no root, naming the unknowns" in {
    val failed = step(model(), -1)
    assert(failed.left.exists {
      case StepFailure.NotSolved(detail) => detail.contains("p, q")
      case _                             => false
    }, failed)
  }

  it should "keep the last solution in the snapshot, and restore one without it from the initial values" in {
    val s    = step(model(), 9).fold(f => fail(f.toString), identity)
    val snap = s.next.snapshot
    assert(math.abs(snap("unknowns")("p").num - 3) < 1e-9, snap)
    val back = kind().restore(snap, ParameterValues.empty).fold(f => fail(f.toString), identity)
    assert(back.snapshot == snap)
    val bare = ujson.Obj("format" -> 1, "states" -> ujson.Obj("x" -> 0.5), "latched" -> ujson.Arr())
    assert(kind().restore(bare, ParameterValues.empty).flatMap(m => step(m, 4).left.map(f => RestoreFailure.Invalid(f.toString))).isRight)
  }

  it should "refuse a residual over an unknown name, a duplicate name, and a start with no root" in {
    val failures = (json: String) => EquationKind.load(json).fold(identity, k => fail(s"loaded ${k.id}"))
    assert(failures(toy.replace("\"p^2 - u\"", "\"p^2 - w\"")) == Vector(UnknownName("unknown p", "w")))
    assert(failures(toy.replace("{ \"name\": \"q\",", "{ \"name\": \"x\",")).contains(DuplicateName("x")))
    assert(failures(toy.replace("\"initial\": 4", "\"initial\": -4")).exists {
      case Unsolved(detail) => detail.contains("p, q")
      case _                => false
    })
  }

  "The solve's Jacobian" should "be computed once at a point, the residuals' scale reading it there (AIACE F_0231)" in {
    val calls = new java.util.concurrent.atomic.AtomicInteger
    val at    = Equations.AtLastPoint(z => { calls.incrementAndGet(); Array(2 * z(0)) })
    val first = at(Array(3.0))
    first(0) = -1  // a caller writing into its copy changes nothing remembered
    val again = at(Array(3.0))
    val other = at(Array(4.0))
    val seen  = (calls.get, again.toVector, other.toVector)
    assert(seen == (2, Vector(6.0), Vector(8.0)), seen)
  }

  "Expressions.terms" should "split a residual into its additive terms as written" in {
    val tree = expression.Expressions.parse("Q_f - Q_r - Q_m").fold(m => fail(m), identity)
    assert(expression.Expressions.terms(tree).size == 3)
    assert(expression.Expressions.parse("a * (b + c)").map(expression.Expressions.terms).exists(_.size == 1))
  }
