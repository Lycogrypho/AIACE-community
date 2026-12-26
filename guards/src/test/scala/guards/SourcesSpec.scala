package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

class SourcesSpec extends AnyFlatSpec:

  private def newlines(s: String) = s.indices.filter(s(_) == '\n')

  "Sources.codeOnly" should "blank comments and string contents, keeping every position" in {
    val text = "val a = 1 // a.get\n/* null\n x */ val b = \"null\"\nval c = 'x'\n"
    val code = Sources.codeOnly(text)
    assert(code.length == text.length)
    assert(newlines(code) == newlines(text))
    assert(!code.contains("a.get") && !code.contains("null"))
    assert(code.contains("val a = 1") && code.contains("val b = \"") && code.contains("val c = '"))
  }

  it should "blank a nested block comment whole" in {
    val code = Sources.codeOnly("/* outer /* inner */ o.get */ val x = 1")
    assert(!code.contains("o.get"))
    assert(code.endsWith("val x = 1"))
  }

  it should "blank a triple-quoted string, quotes inside included" in {
    val code = Sources.codeOnly("val r = \"\"\"\\.get \" null\"\"\"; val y = 2")
    assert(!code.contains("get") && !code.contains("null"))
    assert(code.endsWith("val y = 2"))
  }

  it should "keep the code inside an interpolation and blank the text around it" in {
    val code = Sources.codeOnly("val s = s\"null ${o.get} null\"")
    assert(code.contains("o.get"))
    assert(!code.contains("null"))
  }

  "Sources.mainSources" should "find every main source file, platform directories included, and no test file" in {
    val root = TempTree(
      "shared/src/main/scala/A.scala"      -> "object A",
      "shared/.jvm/src/main/scala/B.scala" -> "object B",
      "shared/.js/src/main/scala/C.scala"  -> "object C",
      "demo/src/main/scala/x/D.scala"    -> "object D",
      "demo/src/main/scala/notes.txt"    -> "not a source",
      "demo/src/test/scala/E.scala"      -> "object E"
    )
    assert(Sources.mainSources(root).map(_.relative).toSet == Set(
      "shared/src/main/scala/A.scala", "shared/.jvm/src/main/scala/B.scala", "shared/.js/src/main/scala/C.scala",
      "demo/src/main/scala/x/D.scala"))
  }

  it should "cover this repository's projects" in {
    val relative = Sources.mainSources(TempTree.repository).map(_.relative)
    Seq("shared/", "controllers/", "runtime/", "demo/", "web/", "guards/").foreach(p => assert(relative.exists(_.startsWith(p)), p))
  }
