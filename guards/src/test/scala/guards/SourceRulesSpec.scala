package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

class SourceRulesSpec extends AnyFlatSpec:

  private def rules(text: String) = SourceRules.violations("X.scala", text).map(_.rule)

  "SourceRules" should "flag Option.get once, on its line" in {
    val found = SourceRules.violations("X.scala", "val a = 1\n\nval x = o.get\n")
    assert(found.map(v => (v.file, v.line)) == Vector(("X.scala", 3)))
    assert(found.forall(_.rule.startsWith("Option.get")))
  }

  it should "pass names that only start with get, and Map.get with its argument" in {
    assert(rules("o.getOrElse(1)\nm.get(k)\ne.getMessage\n").isEmpty)
  }

  it should "accept a .get marked with its reason" in {
    assert(rules("xs.flatMap(m.get) // get-ok: Map.get as a function\n").isEmpty)
  }

  it should "flag null once, and accept it marked with its reason" in {
    assert(rules("val x: String = null\n").size == 1)
    assert(rules("api.call(null) // null-ok: the Java API demands it\n").isEmpty)
    assert(rules("val nullable = Nullable(1)\n").isEmpty)
  }

  it should "flag an Option compared with == Some or == None, either way round" in {
    assert(rules("if o == Some(1) then 1\n").size == 1)
    assert(rules("if o != None then 1\n").size == 1)
    assert(rules("if None == o then 1\n").size == 1)
    assert(rules("if o.contains(1) || o.isEmpty then 1\n").isEmpty)
  }

  it should "ignore comments and strings" in {
    assert(rules("// o.get null == None\nval s = \"o.get null == Some(1)\"\n/** null */\n").isEmpty)
  }

  it should "check code inside an interpolation" in {
    assert(rules("val s = s\"value ${o.get}\"\n").size == 1)
  }

  it should "flag the f interpolator, which formats in the machine's locale (AIACE F_0195)" in {
    assert(rules("val s = f\"gain $g%.4g\"\n") == Vector(rules("val t = f\"\"\"x $y%.2f\"\"\"\n").head))
    assert(rules("val s = f\"gain $g%.4g\"\n").exists(_.contains("Locale.ROOT")))
    assert(rules("val s = String.format(java.util.Locale.ROOT, \"%.4g\", g)\nval buf\"x\" = 1\nval s = s\"f\"\n").isEmpty)
  }

  "In a test" should "flag the environment inside assert or assume, which ScalaTest prints whole when it fails" in {
    def test(text: String) = SourceRules.testViolations("XSpec.scala", text).map(_.rule)
    assert(test("assume(sys.env.contains(\"X\"), \"set X\")\n").size == 1)
    assert(test("assert(System.getenv(\"X\") != null)\n").size == 1)
    assert(test("val measure: Boolean = sys.env.contains(\"X\")\nassume(measure, \"set X\")\n").isEmpty)
    assert(test("// assume(sys.env.contains(\"X\"))\n").isEmpty)
  }

  it should "follow an assert or assume across lines and into its later argument lists (AIACE F_0102)" in {
    def test(text: String) = SourceRules.testViolations("XSpec.scala", text)
    val split = test("val a = 1\nassume(\n  sys.env.contains(\"X\"),\n  \"set X\")\n")
    assert(split.map(_.line) == Vector(2), split)
    assert(test("assertResult(1)(\n  System.getenv(\"X\").length)\n").size == 1)
    assert(test("assert(a == 1)\nval wanted: Boolean = sys.env.contains(\"X\")\n").isEmpty)
  }

  it should "refuse the environment bound whole to a name, which an assert would then print unseen (AIACE F_0102)" in {
    def test(text: String) = SourceRules.testViolations("XSpec.scala", text).map(_.line)
    assert(test("val env = sys.env\nassume(env.contains(\"X\"))\n") == Vector(1))
    assert(test("private lazy val props: Map[String, String] = sys.props.toMap\n") == Vector(1))
    assert(test("def vars = System.getenv()\n") == Vector(1))
    assert(test("val home = sys.props.get(\"java.home\")\nval os = sys.props.getOrElse(\"os.name\", \"\")\n").isEmpty)
    assert(test("val x = System.getenv(\"X\")\n").isEmpty)
  }

  it should "leave a test's .get and null to the test" in {
    assert(SourceRules.testViolations("XSpec.scala", "val x = o.get\nval y: String = null\n").isEmpty)
  }
