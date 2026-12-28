package it.grypho.scala.aiace

import org.scalatest.flatspec.AnyFlatSpec

import runtime.{ImageTar, TarEntry}

import java.nio.file.{Files, Path, Paths}

/** The demonstration's container image, as the tar `sbt demoImage` writes for this machine. Cancelled unless
 *  the tar is there and newer than the code under test: the image is a distribution step, not part of every test run.
 */
class ContainerImageSpec extends AnyFlatSpec:

  // The test JVM may run in the build root or in demo/.
  private val tar: Path =
    Seq(Paths.get("demo", "target", "aiace-demo-image.tar"), Paths.get("target", "aiace-demo-image.tar"))
      .find(Files.exists(_)).getOrElse(Paths.get("demo", "target", "aiace-demo-image.tar"))

  private def built(): Unit =
    assume(Files.exists(tar), s"$tar not found: run sbt demoImage first")
    val stale = Artifacts.classes.flatMap(Artifacts.stale(tar, _)).headOption
    assume(stale.isEmpty, stale.getOrElse(""))

  private lazy val image = ImageTar(tar)

  // The image's own layers - the dependencies, the application, the data directory - are the last three.
  private lazy val own: Vector[Vector[TarEntry]] = image.last(3)

  private def jars(layer: Vector[TarEntry]): Vector[String] = layer.map(_.name).filter(_.endsWith(".jar"))

  "The demonstration's image" should "serve the page on every interface of the container, as user 1000, port 8080" in {
    built()
    val c          = image.config("config")
    val entrypoint = c("Entrypoint").arr.map(_.str).toVector
    assert(entrypoint.headOption.contains("java") && entrypoint.lastOption.contains("it.grypho.scala.aiace.ServerMain"), entrypoint)
    val cmd = c("Cmd").arr.map(_.str).toVector
    assert(cmd == Vector("--listen", "any", "--trusted-network", "--no-browser", "--db-file", "/data/aiace.sqlite"), cmd)
    assert(c("User").str == "1000:1000", c("User"))
    assert(c("ExposedPorts").obj.keySet == Set(s"${http.Api.DefaultPort}/tcp"), c("ExposedPorts"))
    assert(!c.obj.get("Volumes").exists(v => !v.isNull && v.obj.nonEmpty), c.obj.get("Volumes"))
    val env = c("Env").arr.map(_.str)
    assert(!env.exists(_.startsWith("AIACE_DATA_VOLUME=")), env)
  }

  it should "carry the demonstration and its dependencies" in {
    built()
    val Vector(libs, app, data) = own: @unchecked
    val missing = Seq("sqlite-jdbc", "h2-", "leonardo").filterNot(n => jars(libs).exists(_.contains(n)))
    assert(missing.isEmpty, missing)
    val labels = image.config("config")("Labels").obj
    assert(labels.get("org.opencontainers.image.licenses").map(_.str).contains("GPL-3.0-only"), labels)
    assert(labels.get("org.opencontainers.image.title").map(_.str).contains(Aiace.name), labels)
    assert(jars(app).exists(_.startsWith("app/lib/aiace-demo")), jars(app))
    assert(data.exists(e => e.name.stripSuffix("/") == "data" && e.uid == 1000), data.map(_.name))
  }
