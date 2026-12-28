package it.grypho.scala.aiace

import org.scalatest.flatspec.AnyFlatSpec

import java.io.{BufferedReader, InputStreamReader}
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.time.Duration
import java.util.jar.JarFile
import scala.util.Using

/** The demonstration's runnable JAR: `aiace.jar`. Skipped unless `sbt dist` has built `demo/target/aiace.jar`:
 *  the JAR is a distribution step, not part of every test run. Run `sbt dist`, then this suite.
 */
class AssemblySpec extends AnyFlatSpec:

  // The test JVM may run in the build root or in demo/.
  private val jar: Path =
    Seq(Paths.get("demo", "target", "aiace.jar"), Paths.get("target", "aiace.jar")).find(Files.exists(_))
      .getOrElse(Paths.get("demo", "target", "aiace.jar"))

  private val java: String = Artifacts.java

  private def built(): Unit =
    assume(Files.exists(jar), s"$jar not found: run sbt dist first")
    val stale = Artifacts.classes.flatMap(Artifacts.stale(jar, _)).headOption
    assume(stale.isEmpty, stale.getOrElse(""))

  "The runnable JAR" should "name its main class and carry the page, both database drivers, the licence and the notice" in {
    built()
    Using.resource(JarFile(jar.toFile)) { j =>
      def text(n: String) = Option(j.getJarEntry(n)).map(e => String(j.getInputStream(e).readAllBytes(), StandardCharsets.UTF_8))
      val main = Option(j.getManifest).flatMap(m => Option(m.getMainAttributes.getValue("Main-Class")))
      assert(main.contains("it.grypho.scala.aiace.ServerMain"), main)
      val missing = Seq("aiace-ui/index.html", "aiace-ui/aiace.css", "aiace-ui/main.js", "aiace-ui/plotly.min.js",
                        "plantmodel/uf-test.json", "scenario/tuning-test.json", "org/sqlite/JDBC.class", "org/h2/Driver.class")
        .filter(n => Option(j.getJarEntry(n)).isEmpty)
      assert(missing.isEmpty, missing)
      // The page's title is written by hand in its HTML: it follows the one definition of the names.
      assert(text("aiace-ui/index.html").exists(_.contains(s"<title>${Aiace.name} - ${Aiace.title}</title>")))
      // The licence, the Apache text the bundled libraries need, and the inventory (AIACE D_0204).
      assert(text("LICENSE").exists(_.contains("GNU General Public License")) && text("NOTICE").exists(_.startsWith("AIACE")))
      assert(text("LICENSE-APACHE").exists(_.contains("Apache License")))
      val drivers = text("META-INF/services/java.sql.Driver").getOrElse("")
      assert(drivers.contains("org.sqlite.JDBC") && drivers.contains("org.h2.Driver"), drivers)
    }
  }

  it should "carry the open part's licence text" in {
    built()
    Using.resource(JarFile(jar.toFile))(j => assert(Option(j.getJarEntry("COPYING")).isDefined))
  }

  it should "serve the run when started with java -jar" in {
    built()
    val dir = Files.createTempDirectory("aiace-jar")
    val process = ProcessBuilder(java, "-jar", jar.toAbsolutePath.toString, "--no-browser", "--port", "0")
      .directory(dir.toFile).redirectErrorStream(true).start()
    try
      val lines = Artifacts.untilServing(BufferedReader(InputStreamReader(process.getInputStream, StandardCharsets.UTF_8)))
      val address = lines.collectFirst { case l if l.contains("serving http://") => l.substring(l.indexOf("http://")).takeWhile(!_.isWhitespace).stripSuffix(",") }
      info(s"measured: the JAR serves at ${address.getOrElse("-")}")
      assert(address.isDefined)
      // The manifest's Enable-Native-Access (AIACE D_0042) silences sqlite-jdbc's native-library warning under java -jar.
      assert(!lines.exists(_.contains("restricted method")), lines)
      val client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(5)).build()
      val state = address.map(a => client.send(HttpRequest.newBuilder(URI.create(a + "api/state")).timeout(Duration.ofSeconds(10)).GET().build(),
                                               HttpResponse.BodyHandlers.ofString()))
      assert(state.exists(r => r.statusCode == 200 && r.body.contains("uf-test")), state.map(_.statusCode))
      // The kinds this build installs, no other (AIACE D_0205).
      val kinds = state.toVector.flatMap(r => ujson.read(r.body)("controllerKinds").arr.map(_("id").str))
      assert(kinds.contains("pid") && kinds.toSet == app.Controllers.kinds.keySet, kinds)
      val page = address.map(a => client.send(HttpRequest.newBuilder(URI.create(a)).timeout(Duration.ofSeconds(10)).GET().build(),
                                              HttpResponse.BodyHandlers.ofString()))
      assert(page.exists(r => r.statusCode == 200 && r.body.contains("main.js")), page.map(_.statusCode))
    finally
      process.destroyForcibly()
      process.waitFor()
  }
