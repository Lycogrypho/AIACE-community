package it.grypho.scala.aiace
package app

import org.scalatest.flatspec.AnyFlatSpec

class ControllersSpec extends AnyFlatSpec:

  "A configuration file" should "be refused with every failure, and without a parameter set (AIACE F_0166)" in {
    val noSet = """{"contract": "2.0", "controllers": [{"name": "x", "kind": "hold", "kindVersion": 1, "ts": 1,
                  |"inputs": [], "cvs": [], "outputs": [{"alias": "P1", "unit": "%"}]}]}""".stripMargin
    assert(Controllers.read(noSet).left.exists(_.map(_.message).exists(_.contains("parameterSet"))))
    val twice = noSet.replace(""""ts": 1,""", """"ts": 1, "parameterSet": {"ranges": {}},""")
    val two   = twice.replace("]}]}", "]}, " + twice.drop(twice.indexOf("{\"name\"")).dropRight(2) + "]}")
    assert(Controllers.read(twice).map(_.keySet) == Right(Set("hold")))
    assert(Controllers.read(two).left.exists(_.map(_.message).exists(_.contains("two entries of kind hold"))))
    assert(Controllers.read("""{"contract": "1.1", "controllers": []}""").left.exists(_.exists(_.isInstanceOf[controller.configuration.ConfigurationFailure.Version])))
  }
