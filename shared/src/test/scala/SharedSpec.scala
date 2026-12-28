package it.grypho.scala.aiace

import org.scalatest.flatspec.AnyFlatSpec

/** The shared project builds and runs on both platforms (AIACE F_0016). */
class SharedSpec extends AnyFlatSpec:

  "The shared project" should "name the application on the JVM and in Scala.js alike" in {
    assert(Aiace.name == "AIACE-demo")
    assert(Aiace.title == "Advanced Industrial Automation Control Engine")
  }
