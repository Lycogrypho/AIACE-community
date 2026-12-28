package it.grypho.scala.aiace

import org.scalatest.flatspec.AnyFlatSpec

import java.io.{BufferedReader, InputStreamReader}
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.time.Duration
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** The self-contained image: AIACE's JAR with its own Java runtime and a native launcher. Skipped unless
 *  `sbt distImage` has built `demo/target/image/` on this machine's OS.
 */
class ImageSpec extends AnyFlatSpec:

  private val os      = sys.props.getOrElse("os.name", "").toLowerCase
  private val windows = os.contains("win")
  private val mac     = os.contains("mac")

  // The test JVM may run in the build root or in server/.
  private val image: Path =
    Seq(Paths.get("demo", "target", "image"), Paths.get("target", "image")).find(Files.exists(_))
      .getOrElse(Paths.get("demo", "target", "image"))
  private val app      = image.resolve(if mac then s"${Aiace.name}.app" else Aiace.name)
  private val launcher =
    if windows then app.resolve(s"${Aiace.name}.exe")
    else if mac then app.resolve("Contents").resolve("MacOS").resolve(Aiace.name)
    else app.resolve("bin").resolve(Aiace.name)

  private def built(): Unit =
    assume(Files.exists(launcher), s"$launcher not found: run sbt distImage first")
    val jar   = app.resolve(if mac then "Contents/app/aiace.jar" else "app/aiace.jar")
    val stale = Artifacts.classes.flatMap(Artifacts.stale(if Files.exists(jar) then jar else launcher, _)).headOption
    assume(stale.isEmpty, stale.getOrElse(""))

  private def files: Vector[Path] = Using.resource(Files.walk(app))(_.iterator.asScala.toVector)

  "The image" should "carry a launcher, a Java 25 runtime with its legal notices, and AIACE's licence and notice" in {
    built()
    val release = files.find(p => p.getFileName.toString == "release" && Files.isRegularFile(p))
    val version = release.map(p => String(Files.readAllBytes(p), StandardCharsets.UTF_8))
    assert(version.exists(_.contains("JAVA_VERSION=\"25")), version)
    assert(files.exists(p => p.getFileName.toString == "legal" && Files.isDirectory(p)))
    assert(files.exists(_.getFileName.toString == "aiace.jar"))
    assert(Files.exists(app.resolve("LICENSE")) && Files.exists(app.resolve("NOTICE")))
  }

  it should "cap the server's heap in its launcher (AIACE F_0074)" in {
    built()
    val cfg = files.find(_.getFileName.toString == s"${Aiace.name}.cfg").map(p => String(Files.readAllBytes(p), StandardCharsets.UTF_8))
    assert(cfg.exists(_.linesIterator.contains("java-options=-Xmx256m")), cfg)
  }

  it should "serve the run from its launcher, needing no Java installed, without JDK warnings" in {
    built()
    val dir = Files.createTempDirectory("aiace-image")
    val process = ProcessBuilder(launcher.toAbsolutePath.toString, "--no-browser", "--port", "0")
      .directory(dir.toFile).redirectErrorStream(true).start()
    try
      val lines = Artifacts.untilServing(BufferedReader(InputStreamReader(process.getInputStream, StandardCharsets.UTF_8)))
      val address = lines.collectFirst {
        case l if l.contains("serving http://") => l.substring(l.indexOf("http://")).takeWhile(!_.isWhitespace).stripSuffix(",")
      }
      info(s"measured: the image serves at ${address.getOrElse("-")}")
      assert(!lines.exists(_.startsWith("WARNING")), lines)
      val client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(5)).build()
      val state = address.map(a => client.send(HttpRequest.newBuilder(URI.create(a + "api/state")).timeout(Duration.ofSeconds(10)).GET().build(),
                                               HttpResponse.BodyHandlers.ofString()))
      assert(state.exists(r => r.statusCode == 200 && r.body.contains("uf-test")), state.map(_.statusCode))
    finally
      process.descendants().forEach(_.destroyForcibly())
      process.destroyForcibly()
      process.waitFor()
  }

