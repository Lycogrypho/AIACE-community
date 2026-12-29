package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** The CI workflow against the build it runs: a workflow that drifts from the build passes while testing
 *  something else, so the two facts it repeats - the commands and the JDK - are checked here. Leonardo is a release
 *  from Maven Central: the workflow names no version of it.
 */
class CiSpec extends AnyFlatSpec:

  // The tests may run in the build root or in guards/.
  private def file(parts: String*): Option[Path] =
    Seq(Paths.get(".", parts*), Paths.get("..", parts*)).find(Files.exists(_))

  private def text(parts: String*): String =
    file(parts*).map(p => String(Files.readAllBytes(p), StandardCharsets.UTF_8)).getOrElse(fail(s"${parts.mkString("/")} not found"))

  private lazy val workflow = text(".github", "workflows", "ci.yml")
  private lazy val build    = text("build.sbt")

  "The CI workflow" should "run every project's tests and the guards, as an entry closes locally" in {
    assert(workflow.contains("sbt -batch testAll checks"))
    assert(build.contains("addCommandAlias(\"checks\"") && build.contains("testAll"))
    assert(workflow.contains("npm ci"), "without jsdom the render tests would be skipped, not run")
  }

  it should "build on the JDK the build requires" in {
    val floor = """lazy val JdkFloor\s*=\s*(\d+)""".r.findFirstMatchIn(build).map(_.group(1))
    assert(floor.exists(f => workflow.contains(s"java-version: '$f'")), floor)
  }

  it should "pin every action by commit, and cancel a run a newer push supersedes" in {
    val uses = workflow.linesIterator.map(_.trim).filter(l => l.startsWith("- uses:") || l.startsWith("uses:")).toVector
    assert(uses.nonEmpty && uses.forall(_.matches(""".*@[0-9a-f]{40}( #.*)?""")), uses.filterNot(_.matches(""".*@[0-9a-f]{40}( #.*)?""")))
    assert(workflow.contains("cancel-in-progress: true"))
  }

  it should "use GitHub's actions at releases that run on Node 24, not the deprecated Node 20" in {
    // GitHub's runners deprecated Node 20 (2025-09-19); checkout, setup-java, setup-node and cache run on Node 24 from v5,
    // and setup-java v4 receives no updates. The release is the comment beside the commit pin.
    val pinned = """uses:\s*(actions/[\w-]+)@[0-9a-f]{40}\s*#\s*v(\d+)""".r.findAllMatchIn(workflow).map(m => m.group(1) -> m.group(2).toInt).toVector
    assert(pinned.map(_._1).toSet == Set("actions/checkout", "actions/setup-java", "actions/setup-node"), pinned)
    assert(pinned.forall(_._2 >= 5), pinned.filter(_._2 < 5))
  }

  it should "leave no token in the checkout, and run no package's install scripts" in {
    // checkout keeps the token in .git/config unless told not to, for every step after it - two sbt builds here.
    val step     = workflow.linesIterator.dropWhile(!_.contains("actions/checkout@")).toVector
    val checkout = (step.take(1) ++ step.drop(1).takeWhile(!_.trim.startsWith("- "))).mkString("\n")
    assert(checkout.contains("persist-credentials: false"), checkout)
    assert(workflow.contains("npm ci --ignore-scripts"), "npm ci would run the lifecycle scripts of what it installs")
  }


  /** A job's lines, from its key to the next job's. */
  private def jobLines(name: String): Vector[String] =
    val from = workflow.linesIterator.toVector.dropWhile(!_.startsWith(s"  $name:"))
    from.take(1) ++ from.drop(1).takeWhile(l => !"""^  [\w-]+:\s*$""".r.matches(l))

  it should "push the images after the tests, from main, opted in, with a package-writing token, and check they stay private" in {
    val before = workflow.linesIterator.toVector.takeWhile(!_.startsWith("  images:"))
    val from   = jobLines("images")
    val job    = from.mkString("\n")
    assert(from.nonEmpty, "no images job")
    assert(job.contains("needs: test"), "the images do not wait for the tests")
    assert(job.contains("if: github.event_name == 'push' && github.ref == 'refs/heads/main' && vars.PUBLISH_IMAGES == 'true'"))
    assert(job.contains("packages: write") && !jobLines("test").mkString("\n").contains("packages: write"), "the tests may write packages")
    assert(job.contains("sbt -batch demoImagePush") && build.contains("addCommandAlias(\"demoImagePush\""))
    // The private check runs even after a failed push, and nothing calls the API that would change a package.
    assert(job.contains("if: always()") && job.contains("manifests/main") && job.contains("exit 1"), "the images' privacy is not checked")
    assert(!job.contains("api.github.com"), "the job calls GitHub's API")
    // No action of its own: its steps repeat the test job's anchored ones, already pinned and allowed.
    val uses = from.map(_.trim).filter(l => l.startsWith("uses:") || l.startsWith("- uses:"))
    assert(uses.isEmpty, uses)
    val aliases = from.map(_.trim).collect { case l if l.startsWith("- *") => l.drop(3) }
    assert(aliases.nonEmpty && aliases.forall(a => before.exists(_.trim == s"- &$a")), aliases)
  }

  // Both are needed: the workflow links the page, and the build refuses to publish the demonstration without it.
  "The release workflow" should "link the page before it publishes, in a build that cannot publish the demonstration without it" in {
    val commands = text(".github", "workflows", "release.yml").linesIterator.map(_.trim).filter(_.startsWith("run: sbt")).toVector
    val publish  = commands.filter(_.contains("ci-release"))
    assert(publish.nonEmpty && publish.forall(_.contains("buildUi ci-release")), commands)
    assert(build.contains("packagedArtifacts := packagedArtifacts.dependsOn(checkPageJar).value"))
  }
