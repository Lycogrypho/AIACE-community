package it.grypho.scala.aiace
package guards

import java.nio.file.Path

/** The repository guards' entry point (AIACE F_0018, AIACE F_0044): `guards/run <subcommand>` from the repository
 *  root, as the `checkSourceRules`, `checkImportSeam`, `checkScaladoc` and `checkIdCounter` tasks and the
 *  `checks` alias call it.
 *
 *  A guard answers with its exit code, so `main` exits 1 on a violation; the build runs it forked, or the
 *  exit would end sbt's own session (METHODOLOGY 12.1). The verdict itself is [[runAt]], testable without
 *  exiting.
 */
object Guards:

  /** What `main` prints for an unknown subcommand. */
  val Usage = "usage: guards (source-rules | import-seam | definitions | scaladoc | id-counter)"

  /** Runs one guard on the working directory, prints its verdict, and exits 1 if it failed.
   *
   *  @param args the subcommand
   */
  def main(args: Array[String]): Unit =
    runAt(Path.of("").toAbsolutePath, args.toList) match
      case Right(ok)    => println(ok)
      case Left(report) =>
        Console.err.println(report)
        sys.exit(1)

  /** The verdict of one guard on a repository.
   *
   *  @param root the repository root
   *  @param args the subcommand
   *  @return the success line, or the failure report
   */
  def runAt(root: Path, args: List[String]): Either[String, String] = args match
    case "source-rules" :: Nil =>
      val found = SourceRules.scan(root)
      if found.nonEmpty then
        Left(s"checkSourceRules: ${found.size} violation(s) of METHODOLOGY 12.5 in main sources:\n  " + found.mkString("\n  "))
      else
        val files = Sources.mainSources(root).size
        Right(s"checkSourceRules: no Option.get, null or == Some / None in $files main source file(s) under " +
              s"${Sources.mainRoots(root).size} source root(s)")

    case "import-seam" :: Nil =>
      val files = Sources.mainSources(root)
      val found = ImportSeam.violations(files)
      if found.nonEmpty then
        Left(s"checkImportSeam: ${found.size} violation(s) of the library seam (AIACE DesignNotes Q8):\n  " + found.mkString("\n  "))
      else
        Right(s"checkImportSeam: ${ImportSeam.guarded(files)} of ${files.size} main source file(s) lie under a seam " +
              s"(${ImportSeam.Seams.map(_.pkg.split('.').last).mkString(", ")}); none crosses it")

    // AIACE F_0044: after every project's `doc` (the checkScaladoc task runs them first).
    case "scaladoc" :: Nil => Scaladoc.check(root)

    // AIACE F_0019: every shipped plant model loads through the real loader.
    case "definitions" :: Nil => Definitions.check(root)

    // AIACE F_0044: local only, the working documents are not tracked.
    case "id-counter" :: Nil => IdCounter.check(root)

    case _ => Left(Usage)
