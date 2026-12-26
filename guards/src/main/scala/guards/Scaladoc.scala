package it.grypho.scala.aiace
package guards

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** METHODOLOGY 12.6 as a check that fails: Scaladoc builds warning-free (AIACE F_0044).
 *
 *  Scaladoc 3 skips `-Werror` ("Skipping unused scalacOptions: -Werror, -Wconf"), so a broken `[[link]]`
 *  warns and `doc` still succeeds: nothing fails, and the warnings grow unnoticed (SIGMA counted about
 *  seventy before its guard). sbt persists each project's `doc` log under
 *  `target/streams/compile/doc/_global/streams/out`; this reads those, so the task that calls it runs
 *  every project's `doc` first. The toolchain line "Option -classpath was updated", printed once per
 *  project, has no warning header and is ignored by construction.
 */
object Scaladoc:

  /** One warning.
   *
   *  @param site    the file and line, `/`-separated
   *  @param message Scaladoc's first line about it, empty if none was found
   */
  final case class Warning(site: String, message: String):
    override def toString: String = if message.isEmpty then site else s"$site - $message"

  private val Header  = """-- Warning: (\S+?:\d+):\d+""".r.unanchored
  private val Message = """^\[warn]\s+\|\s*(\S.*)$""".r
  private val LogPath = Path.of("target", "streams", "compile", "doc", "_global", "streams", "out")

  /** The warnings of one `doc` log, in order, each with the first message line after its header (the
   *  lines between hold the source line and its caret).
   *
   *  @param log the log's text
   *  @return the warnings, deduplicated: a log may hold one twice
   */
  def warnings(log: String): Vector[Warning] =
    val lines = log.linesIterator.toVector
    lines.indices.toVector.flatMap { i =>
      Header.findFirstMatchIn(lines(i)).map { m =>
        val message = lines.slice(i + 1, i + 7).collectFirst { case Message(text) if text.head.isUpper => text.trim }
        Warning(m.group(1).replace('\\', '/'), message.getOrElse(""))
      }
    }.distinct

  /** Every project's persisted `doc` log: each top-level directory's, and a cross-project's `.jvm` / `.js`. A
   *  directory with a `build.sbt` of its own is another build, not a project of this one.
   *
   *  @param root the repository root
   *  @return the logs that exist, sorted
   */
  def logs(root: Path): Vector[Path] =
    def dirs(p: Path): Vector[Path] =
      if !Files.isDirectory(p) then Vector.empty
      else Using.resource(Files.list(p))(_.iterator.asScala.filter(Files.isDirectory(_)).toVector)
    val projects = dirs(root).filterNot(d => Set("target", "project", ".git", ".idea", ".bsp")(d.getFileName.toString))
      .filterNot(d => Files.exists(d.resolve("build.sbt")))
    (projects ++ projects.flatMap(dirs)).map(_.resolve(LogPath)).filter(Files.isRegularFile(_)).sorted

  /** The verdict on a repository whose projects have just run `doc`.
   *
   *  @param root the repository root
   *  @return the success line, or the report; no log at all is a failure, since a guard that found nothing
   *          to read must not say the documentation is clean
   */
  def check(root: Path): Either[String, String] =
    val found = logs(root)
    if found.isEmpty then Left("checkScaladoc: no doc log under */target/streams - run `sbt doc` first")
    else
      val all = found.flatMap(p => warnings(Files.readString(p))).distinct
      if all.nonEmpty then
        Left(s"checkScaladoc: ${all.size} Scaladoc warning(s) (METHODOLOGY 12.6):\n  " + all.mkString("\n  "))
      else Right(s"checkScaladoc: Scaladoc is warning-free in ${found.size} project log(s)")
