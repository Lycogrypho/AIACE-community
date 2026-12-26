package it.grypho.scala.aiace

import org.scalatest.flatspec.AnyFlatSpec

import java.io.{BufferedReader, StringReader}
import java.nio.file.Files
import java.nio.file.attribute.FileTime

class ArtifactsSpec extends AnyFlatSpec:

  "A built artifact" should "be judged stale when a file of the build is newer, fresh otherwise (AIACE F_0058)" in {
    val dir      = Files.createTempDirectory("aiace-classes")
    val artifact = Files.createTempFile("aiace", ".jar")
    val classFile = Files.writeString(dir.resolve("A.class"), "x")
    Files.setLastModifiedTime(artifact, FileTime.fromMillis(2_000_000L))
    Files.setLastModifiedTime(classFile, FileTime.fromMillis(1_000_000L))
    assert(Artifacts.stale(artifact, dir).isEmpty)
    Files.setLastModifiedTime(classFile, FileTime.fromMillis(3_000_000L))
    assert(Artifacts.stale(artifact, dir).exists(_.contains("older")))
  }

  "A server's output" should "be read up to and including the line that gives its address" in {
    val out = BufferedReader(StringReader("WARNING: x\nAIACE: serving http://127.0.0.1:1/\nlater\n"))
    assert(Artifacts.untilServing(out) == Vector("WARNING: x", "AIACE: serving http://127.0.0.1:1/"))
  }
