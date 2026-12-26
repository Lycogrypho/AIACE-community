package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

class GuardsSpec extends AnyFlatSpec:

  private val controllers = "demo/src/main/resources/controller/uf-test.json"
  private val controllersText: String =
    Option(getClass.getResourceAsStream(app.Controllers.File)).map(in => String(in.readAllBytes(), "UTF-8"))
      .getOrElse(fail(s"${app.Controllers.File} not on the classpath"))

  "Guards.runAt" should "refuse an unknown subcommand with the usage" in {
    assert(Guards.runAt(TempTree.repository, List("nope")) == Left(Guards.Usage))
  }

  it should "pass both guards on this repository" in {
    val root = TempTree.repository
    assert(Guards.runAt(root, List("source-rules")).isRight)
    assert(Guards.runAt(root, List("import-seam")).isRight)
  }

  it should "fail checkScaladoc, not pass it, when there is no doc log to read" in {
    assert(Guards.runAt(TempTree("README.md" -> ""), List("scaladoc")).left.exists(_.contains("sbt doc")))
  }

  it should "fail checkScaladoc on a log with a warning" in {
    val log  = "[warn] -- Warning: demo\\src\\main\\scala\\X.scala:3:1 ---\n[warn]    |  Couldn't resolve it\n"
    val root = TempTree("demo/target/streams/compile/doc/_global/streams/out" -> log)
    assert(Guards.runAt(root, List("scaladoc")).left.exists(_.contains("demo/src/main/scala/X.scala:3")))
  }

  it should "load every shipped plant model, and hold the built-in list to the files shipped" in {
    assert(Guards.runAt(TempTree.repository, List("definitions")).isRight, Guards.runAt(TempTree.repository, List("definitions")))
    val dir  = "demo/src/main/resources/plantmodel"
    val good = plantmodel.PlantModels.text("uf-test").fold(f => fail(f.mkString), identity)
    val broken = Guards.runAt(TempTree(s"$dir/uf-test.json" -> "{}", s"$dir/uf-test.svg" -> ""), List("definitions"))
    assert(broken.left.exists(_.contains("uf-test.json")), broken)
    val unlisted = Guards.runAt(TempTree(s"$dir/uf-test.json" -> good, s"$dir/uf-test.svg" -> "",
                                         s"$dir/other.json" -> good.replace("\"id\": \"uf-test\"", "\"id\": \"other\"")),
                                List("definitions"))
    assert(unlisted.left.exists(_.contains("other")), unlisted)
    val noDiagram = Guards.runAt(TempTree(s"$dir/uf-test.json" -> good), List("definitions"))
    assert(noDiagram.left.exists(_.contains("uf-test.svg")), noDiagram)
  }

  it should "load every shipped scenario against uf-test and the open kinds, and hold the list to the files" in {
    val dir  = "demo/src/main/resources"
    val good = plantmodel.PlantModels.text("uf-test").fold(f => fail(f.mkString), identity)
    val base = Seq(s"$dir/plantmodel/uf-test.json" -> good, s"$dir/plantmodel/uf-test.svg" -> "", controllers -> controllersText)
    val ok   = app.Scenarios.ids.map(id => s"$dir/scenario/$id.json" -> app.Scenarios.text(id).fold(e => fail(e), identity))
    assert(Guards.runAt(TempTree((base ++ ok)*), List("definitions")).isRight)
    val broken = (base ++ ok) :+ (s"$dir/scenario/manual-intervention.json" ->
      app.Scenarios.text("manual-intervention").fold(e => fail(e), identity).replace("\"FCV2\": 80", "\"FCV9\": 80"))
    val refused = Guards.runAt(TempTree(broken*), List("definitions"))
    assert(refused.left.exists(r => r.contains("manual-intervention") && r.contains("FCV9")), refused)
  }

  it should "hold the open controllers' file to configure its kinds and to be shipped (AIACE F_0166, AIACE F_0201)" in {
    val dir  = "demo/src/main/resources"
    val good = plantmodel.PlantModels.text("uf-test").fold(f => fail(f.mkString), identity)
    val rest = Seq(s"$dir/plantmodel/uf-test.json" -> good, s"$dir/plantmodel/uf-test.svg" -> "")
    val broken = Guards.runAt(TempTree((rest :+ (controllers -> controllersText.take(controllersText.length / 2)))*), List("definitions"))
    assert(broken.left.exists(_.contains("controller uf-test.json:")), broken)
    val missing = Guards.runAt(TempTree(rest*), List("definitions"))
    assert(missing.left.exists(_.contains("controller uf-test.json is not shipped")), missing)
  }
  it should "fail with a report naming the file and line" in {
    val root = TempTree(
      "demo/src/main/scala/X.scala"              -> "package it.grypho.scala.aiace\n\nobject X:\n  val v = o.get\n",
      "controllers/src/main/scala/controller/Y.scala"   -> "package it.grypho.scala.aiace\npackage controller\n\nimport java.sql.Connection\n\nobject Y\n"
    )
    val rules = Guards.runAt(root, List("source-rules"))
    val seam  = Guards.runAt(root, List("import-seam"))
    assert(rules.left.exists(_.contains("demo/src/main/scala/X.scala:4")))
    assert(seam.left.exists(_.contains("controllers/src/main/scala/controller/Y.scala:4")))
  }
