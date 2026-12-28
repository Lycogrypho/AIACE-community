package it.grypho.scala.aiace

import java.io.BufferedReader
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** What the distribution suites (`AssemblySpec`, `ImageSpec`) share: whether an artifact in `target` is the build
 *  of the code under test, and how a started server's output is read.
 *
 *  Published in aiace-demo's tests JAR (classifier `tests`): its public signatures stay within a major version.
 */
object Artifacts:

  /** The compiled classes and resources of every project the JAR bundles from this repository - the demonstration's
   *  (`buildUi` copies the page there too), the controllers', the runtime's and the shared ones (AIACE F_0160) - those that
   *  are directories. */
  def classes: Vector[Path] =
    of(classOf[http.Api], classOf[controller.pid.PidController], classOf[runtime.Clock], classOf[protocol.RunState])

  /** The compiled classes and resources holding each of `classes`, those that are directories (a project's, not a
   *  library's JAR).
   *
   *  @param classes one class of each project
   */
  def of(classes: Class[?]*): Vector[Path] =
    classes.toVector.flatMap(c =>
      Try(Paths.get(c.getProtectionDomain.getCodeSource.getLocation.toURI)).toOption.filter(Files.isDirectory(_)))

  /** The JVM running the tests, a JDK 25, to start a JAR with: the `java` on PATH may be another (an
   *  older Java, on a development machine). */
  def java: String =
    val exe = if sys.props.getOrElse("os.name", "").toLowerCase.contains("win") then "java.exe" else "java"
    sys.props.get("java.home").fold(exe)(h => Paths.get(h, "bin", exe).toString)

  /** Why `artifact` is not the build of the code in `classes`, if a file there is newer (AIACE F_0058): a stale JAR or
   *  image would pass or fail for code that is not the code under test.
   *
   *  @param artifact the JAR, or the image's copy of it
   *  @param classes  the build's classes and resources
   */
  def stale(artifact: Path, classes: Path): Option[String] =
    val built  = Files.getLastModifiedTime(artifact).toMillis
    val newest = Using.resource(Files.walk(classes))(_.iterator.asScala.filter(Files.isRegularFile(_))
                   .map(Files.getLastModifiedTime(_).toMillis).maxOption)
    newest.filter(_ > built).map(_ => s"$artifact is older than the code under test: run sbt dist (or distImage) first")

  /** The lines a started server prints up to and including its `serving` line, at most 50. */
  def untilServing(out: BufferedReader): Vector[String] =
    @annotation.tailrec
    def loop(acc: Vector[String]): Vector[String] =
      Option(out.readLine()) match
        case Some(l) if l.contains("serving http://") || acc.size >= 49 => acc :+ l
        case Some(l)                                                     => loop(acc :+ l)
        case None                                                        => acc
    loop(Vector.empty)
