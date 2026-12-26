package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

class ScaladocSpec extends AnyFlatSpec:

  // A real `guards/doc` log (2026-11-10), with a broken link planted in Guards.scala for the occasion.
  private val RealLog =
    """[info] Skipping unused scalacOptions: -Werror, -Wconf
      |[warn] Option -classpath was updated
      |[warn] -- Warning: guards\src\main\scala\guards\Guards.scala:16:6 ---------------------
      |[warn] 16 |  val Usage = "usage: guards (source-rules | import-seam)"
      |[warn]    |      ^
      |[warn]    |      Couldn't resolve a member for the given link query: NoSuchThing
      |[warn] two warnings found
      |[info] Main Scala API documentation successful.
      |""".stripMargin

  "Scaladoc.warnings" should "read a warning's site and its message from a real log" in {
    assert(Scaladoc.warnings(RealLog) == Vector(Scaladoc.Warning(
      "guards/src/main/scala/guards/Guards.scala:16", "Couldn't resolve a member for the given link query: NoSuchThing")))
  }

  it should "ignore the toolchain line printed once per project" in {
    assert(Scaladoc.warnings("[warn] Option -classpath was updated\n[warn] one warning found\n").isEmpty)
  }

  it should "report a warning logged twice once" in {
    assert(Scaladoc.warnings(RealLog + RealLog).size == 1)
  }

  "Scaladoc.logs" should "find each project's persisted doc log, a cross-project's halves included" in {
    val out  = "target/streams/compile/doc/_global/streams/out"
    val root = TempTree(s"demo/$out" -> "", s"shared/.jvm/$out" -> "", s"shared/.js/$out" -> "", "web/target/other" -> "")
    assert(Scaladoc.logs(root).map(p => root.relativize(p).toString.replace('\\', '/')).toSet ==
      Set(s"demo/$out", s"shared/.jvm/$out", s"shared/.js/$out"))
  }

  it should "leave out a nested build's projects, which this build does not document" in {
    val out  = "target/streams/compile/doc/_global/streams/out"
    val root = TempTree(s"demo/$out" -> "", "copy/build.sbt" -> "", s"copy/$out" -> "", s"copy/demo/$out" -> "")
    assert(Scaladoc.logs(root).map(p => root.relativize(p).toString.replace('\\', '/')) == Vector(s"demo/$out"))
  }
