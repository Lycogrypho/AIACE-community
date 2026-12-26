package it.grypho.scala.aiace
package guards

import java.nio.file.{Files, Path}

/** The shared ID counter as a check that fails (METHODOLOGY 2): the "Next free ID" in CLAUDE.md
 *  is above every ID issued, and no ID heads two entries.
 *
 *  An ID is issued when an entry is written, so the issued IDs are the **headings** of ToDo.md and Done.md
 *  (`### P3.1 - F_nnnn - ...`, `## F_nnnn - ...`, `nnnn` four digits); the IDs the prose cites, another
 *  project's among them, are never read. A heading's parts are separated by a hyphen, an en dash or an
 *  em dash (the METHODOLOGY 3 and 5 templates write the em dash), and its ID may be followed by the
 *  origin it cites in parentheses (`F_nnnn (AIACE F_nnnn)`), which is never read either. Local only:
 *  the three documents are working documents, not tracked (METHODOLOGY 1), so no CI can run it.
 */
object IdCounter:

  private val Counter = """Next free ID:\s*\*\*(\d{4})\*\*""".r.unanchored
  // A hyphen, an en dash (U+2013) or an em dash (U+2014): escaped for the regex engine, so the source stays ASCII.
  private val Dash    = """[-\u2013\u2014]"""
  private val Heading = s"""(?m)^#{2,3}\\s+(?:P\\d+\\.\\d+\\s+$Dash\\s+)?([FDRL]_\\d{4})(?:\\s+\\([^)\\n]*\\))?\\s+$Dash""".r

  /** The counter written in CLAUDE.md.
   *
   *  @param claude CLAUDE.md's text
   *  @return the next free number, if the line is there
   */
  def next(claude: String): Option[Int] =
    Counter.findFirstMatchIn(claude).map(_.group(1).toInt)

  /** The IDs a working document issues: those of its entry headings, in order.
   *
   *  @param document ToDo.md's or Done.md's text
   *  @return the IDs, as `F_nnnn`
   */
  def issued(document: String): Vector[String] =
    Heading.findAllMatchIn(document).map(_.group(1)).toVector

  /** The verdict on a repository's working documents.
   *
   *  @param root the repository root
   *  @return the success line, or the report; a missing document is a failure, not a pass
   */
  def check(root: Path): Either[String, String] =
    val names   = Vector("CLAUDE.md", "ToDo.md", "Done.md")
    val missing = names.filterNot(n => Files.isRegularFile(root.resolve(n)))
    if missing.nonEmpty then
      Left(s"checkIdCounter: no ${missing.mkString(", ")} at $root - the working documents are local, not tracked")
    else
      def read(name: String) = Files.readString(root.resolve(name))
      next(read("CLAUDE.md")) match
        case None => Left("checkIdCounter: CLAUDE.md has no \"Next free ID: **####**\" line")
        case Some(counter) =>
          val ids      = issued(read("ToDo.md")) ++ issued(read("Done.md"))
          val reached  = ids.filter(_.drop(2).toInt >= counter).distinct
          val repeated = ids.groupBy(identity).collect { case (id, all) if all.size > 1 => id }.toVector.sorted
          val problems =
            reached.map(id => s"$id is not below the next free ID $counter: issue the next one and raise the counter") ++
              repeated.map(id => s"$id heads more than one entry (done but not moved out of ToDo.md?)")
          if problems.nonEmpty then Left(s"checkIdCounter: ${problems.size} problem(s):\n  " + problems.mkString("\n  "))
          else
            val highest = ids.maxByOption(_.drop(2).toInt).getOrElse("none")
            Right(s"checkIdCounter: the next free ID $counter is above all ${ids.size} issued (highest $highest), none repeated")
