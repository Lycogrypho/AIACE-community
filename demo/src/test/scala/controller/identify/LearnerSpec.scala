package it.grypho.scala.aiace
package controller
package identify

import it.grypho.scala.leonardo.control.ArxMimoModel
import org.scalatest.flatspec.AnyFlatSpec

class LearnerSpec extends AnyFlatSpec:

  private val model = testkit.Rig.model

  "An identified model's JSON" should "read back as the model written" in {
    val back = ArxJson.read(ArxJson.write(model))
    val same = back.exists(m => m.nk == model.nk && m.arx.a.map(_.toVector) == model.arx.a.map(_.toVector) &&
                                m.arx.b.map(_.toVector) == model.arx.b.map(_.toVector))
    assert(same, back)
  }

  it should "refuse a block whose size overflows, not wrap it round to the data it carries (AIACE F_0131)" in {
    // 65 536 x 65 537 wraps to 65 536 as an Int product.
    val block = ujson.Obj("rows" -> 65536, "cols" -> 65537, "data" -> ujson.Arr.from(Vector.fill(65536)(ujson.Num(0))))
    val read  = ArxJson.read(ujson.Obj("nk" -> 1, "a" -> ujson.Arr(), "b" -> ujson.Arr(block)))
    assert(read.isEmpty, read.map(_.arx.b.map(b => (b.rows, b.cols))))
  }

  "A model" should "fit a controller only with the orders and delay Learn identifies (AIACE F_0131)" in {
    val (p, m) = (model.arx.a.head.rows, model.arx.b.head.cols)
    assert(model.misfit(p, m).isEmpty)
    def delayed(nk: Int)  = model.copy(nk = nk)
    def ordered(na: Int, nb: Int) =
      ArxModel(ArxMimoModel(Vector.fill(na)(model.arx.a.head), Vector.fill(nb)(model.arx.b.head)), model.nk)
    val refused = Vector(delayed(0), delayed(-1), delayed(ArxModel.MaxDelay + 1), delayed(5000),
                         ordered(ArxModel.MaxOrder + 1, 1), ordered(1, 0), ordered(1, ArxModel.MaxOrder + 1))
      .map(_.misfit(p, m))
    assert(refused.forall(_.isDefined), refused)
  }
