package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

import Sources.SourceFile

class ImportSeamSpec extends AnyFlatSpec:

  private val Header = "package it.grypho.scala.aiace\n"

  private val contract   = SourceFile("shared/src/main/scala/contract/Values.scala",
    Header + "package contract\n\nimport upickle.default.ReadWriter\n\nfinal case class Values(m: Map[String, Double])\n")
  private val serverMain = SourceFile("demo/src/main/scala/ServerMain.scala",
    Header + "\nobject ServerMain:\n  def main(args: Array[String]): Unit = ()\n")
  private val plantModel = SourceFile("demo/src/main/scala/plantmodel/UfTest.scala",
    Header + "package plantmodel\n\nimport contract.Values\n\nobject UfTest:\n  def load(): Values = Values(Map.empty)\n")
  private val design     = SourceFile("controllers/src/main/scala/controller/pid/Design.scala",
    Header + "package controller\npackage pid\n\nenum Design:\n  case Nmss, Observer\n")

  private val expressions = SourceFile("controllers/src/main/scala/expression/Expressions.scala",
    Header + "package expression\n\nimport it.grypho.scala.leonardo.parser.Parser\n\nobject Expressions:\n  def parse(t: String): Boolean = true\n")

  private def controller(body: String) =
    SourceFile("controllers/src/main/scala/controller/Pid.scala", Header + "package controller\n\n" + body + "\n")

  private def seam(files: SourceFile*) =
    ImportSeam.violations(Vector(contract, serverMain, plantModel, design, expressions) ++ files)

  "A controller" should "reach the contract, its own packages, Leonardo, ujson and the standard library" in {
    val clean = controller(
      """import contract.Values
        |import it.grypho.scala.aiace.contract.Mode
        |import it.grypho.scala.leonardo.control.{pidStep, dlqr as lqr}
        |import ujson.Value
        |import scala.util.Try, java.util.Locale
        |import pid.Design
        |
        |object Pid:
        |  def f(v: Values): Double =
        |    import v.*
        |    scala.math.max(1.0, Design.Nmss.ordinal.toDouble)
        |""".stripMargin)
    assert(seam(clean).isEmpty)
  }

  it should "reach the expression helper it shares with the plant models (AIACE F_0033, AIACE DesignNotes Q50)" in {
    val clean = controller("import expression.Expressions\nimport it.grypho.scala.aiace.expression.Expressions as E\n\n" +
                           "object Pid:\n  val ok = expression.Expressions.parse(\"x\")\n")
    assert(seam(clean).isEmpty)
  }

  it should "not import another AIACE package, by its full name or relatively" in {
    assert(seam(controller("import it.grypho.scala.aiace.plantmodel.UfTest\n\nobject Pid")).size == 1)
    assert(seam(controller("import plantmodel.UfTest\n\nobject Pid")).size == 1)
    assert(seam(controller("import _root_.it.grypho.scala.aiace.plantmodel.*\n\nobject Pid")).size == 1)
  }

  it should "not reach one through a selector list" in {
    val found = seam(controller("import it.grypho.scala.aiace.{contract, plantmodel}\n\nobject Pid"))
    assert(found.size == 1)
    assert(found.forall(_.rule.contains("it.grypho.scala.aiace.plantmodel")))
  }

  it should "not name one in code without an import" in {
    assert(seam(controller("object Pid:\n  val v = plantmodel.UfTest.load()\n")).size == 1)
  }

  it should "not reach a definition of the root package" in {
    assert(seam(controller("object Pid:\n  def go(): Unit = ServerMain.main(Array.empty)\n")).size == 1)
  }

  it should "not reach the I/O, network or database parts of the JDK" in {
    assert(seam(controller("import java.nio.file.Files\n\nobject Pid")).size == 1)
    assert(seam(controller("object Pid:\n  val c = java.sql.DriverManager.getConnection(\"x\")\n")).size == 1)
  }

  it should "not import a library beyond ujson, even inside a method" in {
    assert(seam(controller("object Pid:\n  def f(): Unit =\n    import upickle.default.*\n    ()\n")).size == 1)
    assert(seam(controller("import upickle.*\n\nobject Pid")).size == 1)
  }

  it should "be judged on code only, never on comments or strings" in {
    val text = "// import plantmodel.UfTest\nobject Pid:\n  val s = \"plantmodel.UfTest.load()\"\n"
    assert(seam(controller(text)).isEmpty)
  }

  "A bare name" should "not count as reaching a package of the same name: a field called controller is no import" in {
    val field = SourceFile("demo/src/main/scala/plantmodel/Phase.scala",
      Header + "package plantmodel\n\nfinal case class PhaseDef(name: String, controller: Boolean)\n")
    assert(seam(field).isEmpty)
    val used = SourceFile("demo/src/main/scala/plantmodel/Use.scala",
      Header + "package plantmodel\n\nobject Use:\n  val d = controller.pid.Design.Nmss\n")
    assert(seam(used).size == 1, "a qualified name through the package still counts")
  }

  "A plant model" should "never reach a controller, and may reach anything else" in {
    val bad  = SourceFile("demo/src/main/scala/plantmodel/Bad.scala",
      Header + "package plantmodel\n\nimport controller.pid.Design\n\nobject Bad\n")
    val fine = SourceFile("demo/src/main/scala/plantmodel/Fine.scala",
      Header + "package plantmodel\n\nimport java.nio.file.Files\n\nobject Fine:\n  def go(): Unit = ServerMain.main(Array.empty)\n")
    assert(seam(bad).size == 1)
    assert(seam(fine).isEmpty)
  }

  "The expression helper" should "reach only Leonardo and the standard library: it travels with the controllers (AIACE Q50)" in {
    def helper(body: String) =
      SourceFile("controllers/src/main/scala/expression/X.scala", Header + "package expression\n\n" + body + "\n")
    assert(seam(helper("import it.grypho.scala.leonardo.core._Expression\nimport scala.util.Try\n\nobject X")).isEmpty)
    assert(seam(helper("import contract.Values\n\nobject X")).size == 1)
    assert(seam(helper("import plantmodel.UfTest\n\nobject X")).size == 1)
    assert(seam(helper("import ujson.Value\n\nobject X")).size == 1)
  }

  "The contract" should "reach no other AIACE package: it travels with the controllers" in {
    val bad = SourceFile("controllers/src/main/scala/contract/Bad.scala",
      Header + "package contract\n\nimport plantmodel.UfTest\n\ntrait Bad\n")
    assert(seam(bad).size == 1)
  }

  "The import seam" should "hold on this repository" in {
    assert(ImportSeam.scan(TempTree.repository).isEmpty)
  }
