package it.grypho.scala.aiace
package app

import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class ScenarioLibrarySpec extends AnyFlatSpec:

  private def withDir(test: ScenarioLibrary => Unit): Unit =
    val root = Files.createTempDirectory("aiace-library")
    val lib  = ScenarioLibrary(root.resolve(ScenarioLibrary.Directory))
    try test(lib)
    finally
      lib.names.foreach(lib.delete)
      Files.deleteIfExists(lib.dir)
      Files.deleteIfExists(root)

  "A scenario library" should "list nothing before its directory exists, and create it on the first save" in withDir { lib =>
    assert(lib.names.isEmpty && !Files.exists(lib.dir))
    assert(lib.save("b", "{}").isRight && lib.save("a", "[]").isRight)
    assert(lib.names == Vector("a", "b"))
    assert(lib.text("a") == Right("[]"))
  }

  it should "replace a scenario saved again under its name, and delete it" in withDir { lib =>
    assert(lib.save("a", "1").isRight && lib.save("a", "2").isRight)
    assert(lib.text("a") == Right("2"))
    assert(lib.delete("a").isRight && lib.names.isEmpty)
    assert(lib.delete("a").isLeft && lib.text("a").isLeft)
  }

  it should "refuse every name that is not a plain file name" in withDir { lib =>
    for bad <- Vector("", "../x", "a/b", "a\\b", ".hidden", "-x", "a b", "x" * (ScenarioLibrary.MaxName + 1)) do
      assert(!ScenarioLibrary.valid(bad), bad)
      assert(lib.save(bad, "{}").isLeft && lib.text(bad).isLeft && lib.delete(bad).isLeft, bad)
    assert(!Files.exists(lib.dir), "nothing written")
  }

  it should "refuse a device name of Windows, whatever its case (AIACE F_0226)" in withDir { lib =>
    for bad <- Vector("nul", "NUL", "con", "Prn", "aux", "com1", "COM9", "lpt1", "Lpt0") do
      assert(!ScenarioLibrary.valid(bad), bad)
      assert(lib.save(bad, "{}").left.exists(_.contains("a device name")), bad)
    assert(!Files.exists(lib.dir), "nothing written")
    assert(Vector("null", "con1x", "com", "com10", "nul-day").forall(ScenarioLibrary.valid))
  }

  it should "replace a scenario whole: a reader meanwhile sees the old text or the new, never part (AIACE F_0226)" in withDir { lib =>
    val (a, b) = ("[" + "1," * 200000 + "1]", "[" + "2," * 200000 + "2]")
    assert(lib.save("big", a).isRight)
    val stop  = java.util.concurrent.atomic.AtomicBoolean(false)
    val seen  = java.util.concurrent.ConcurrentLinkedQueue[String]()
    val reader = Thread(() => while !stop.get() do lib.text("big").foreach(t => if t != a && t != b then seen.add(t.take(40))))
    reader.start()
    (1 to 40).foreach(i => lib.save("big", if i % 2 == 0 then a else b))
    stop.set(true)
    reader.join()
    val last  = lib.save("big", b)
    val files = scala.util.Using.resource(Files.list(lib.dir))(_.iterator.asScala.map(_.getFileName.toString).toVector)
    val partial = seen.size
    assert(partial == 0, seen)
    assert(last.isRight && lib.text("big") == Right(b), last)
    assert(files == Vector("big.json"), files)
  }

  it should "refuse to read a scenario over its size cap (AIACE F_0229)" in withDir { lib =>
    Files.createDirectories(lib.dir)
    Files.writeString(lib.dir.resolve("huge.json"), "x" * (ScenarioLibrary.MaxBytes + 1))
    assert(lib.text("huge").left.exists(_.contains(s"over ${ScenarioLibrary.MaxBytes} bytes")), lib.text("huge").left)
  }

  it should "check each scenario again only when its file or the run changed (AIACE F_0229)" in withDir { lib =>
    val checks = java.util.concurrent.atomic.AtomicInteger(0)
    def fits(t: String): Option[String] = { checks.incrementAndGet(); Option.when(t == "bad")("does not fit") }
    lib.save("a", "good"); lib.save("b", "bad"): Unit
    assert(lib.checked("run 1")(fits) == Vector("a" -> None, "b" -> Some("does not fit")) && checks.get == 2)
    assert(lib.checked("run 1")(fits) == Vector("a" -> None, "b" -> Some("does not fit")) && checks.get == 2, "nothing re-read")
    lib.save("b", "good, now"): Unit
    assert(lib.checked("run 1")(fits) == Vector("a" -> None, "b" -> None) && checks.get == 3, "the file changed")
    assert(lib.checked("run 2")(fits).size == 2 && checks.get == 5, "another run checks all again")
    lib.delete("a"): Unit
    assert(lib.checked("run 2")(fits) == Vector("b" -> None) && checks.get == 5)
    Files.writeString(lib.dir.resolve("huge.json"), "x" * (ScenarioLibrary.MaxBytes + 1))
    assert(lib.checked("run 2")(fits).toMap.get("huge").flatten.exists(_.contains("bytes")) && checks.get == 5, "too big: not checked")
  }

  it should "ignore files that are not scenarios it could name" in withDir { lib =>
    Files.createDirectories(lib.dir)
    Files.writeString(lib.dir.resolve("notes.txt"), "x")
    Files.writeString(lib.dir.resolve("bad name.json"), "{}")
    assert(lib.names.isEmpty)
    Files.delete(lib.dir.resolve("notes.txt"))
    Files.delete(lib.dir.resolve("bad name.json"))
  }

  it should "make a library name of a file's name" in {
    assert(ScenarioLibrary.nameOf("my day.json") == "my-day")
    assert(ScenarioLibrary.nameOf("C:\\x\\step.json") == "step")
    assert(ScenarioLibrary.nameOf("../../etc.json") == "etc")
    assert(ScenarioLibrary.nameOf("...json") == "")
    assert(ScenarioLibrary.nameOf("é.json") == "")
  }

  it should "sit beside the database" in {
    val db = Path.of("data", "aiace.sqlite")
    assert(ScenarioLibrary.beside(db).dir == db.toAbsolutePath.normalize.getParent.resolve("scenarios"))
  }
