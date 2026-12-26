package it.grypho.scala.aiace
package plantmodel

import org.scalatest.flatspec.AnyFlatSpec

class ShippedSpec extends AnyFlatSpec:

  "A shipped definition" should "say a text that is not UTF-8 cannot be read, never throw" in {
    val bad = Shipped.text("shipped-test", "latin1", Vector("latin1"), "test file")
    assert(bad.left.exists(_.contains("test file 'latin1' is not UTF-8 text")), bad)
    assert(Shipped.text("shipped-test", "absent", Vector("absent"), "test file") == Left("no test file 'absent'"))
  }
