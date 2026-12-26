package it.grypho.scala.aiace

import org.scalatest.flatspec.AnyFlatSpec

import java.io.DataInputStream

/** What the build promises (AIACE F_0016): class files for the JDK floor of AIACE O45. */
class BuildSpec extends AnyFlatSpec:

  "A server class file" should "target the JDK floor, Java 25 (class-file major 69)" in {
    val major = Option(ServerMain.getClass.getResourceAsStream("ServerMain$.class")).map { in =>
      val data = DataInputStream(in)
      try
        data.readInt()             // magic
        data.readUnsignedShort()   // minor
        data.readUnsignedShort()
      finally data.close()
    }
    assert(major.contains(69))
  }
