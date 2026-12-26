package it.grypho.scala.aiace

/** What the build says about the server. */
object Build:

  /** AIACE's version, from the JAR's manifest (`Implementation-Version`, written by sbt from sbt-dynver's
   *  version), or `development` when run from the classes (`sbt demo/run`). Read at run time rather than
   *  generated into the sources: dynver's version of a dirty tree changes every minute, and a generated
   *  source would recompile `shared` and everything after it each time (AIACE DesignNotes Q40).
   */
  val version: String =
    Option(getClass.getPackage).flatMap(p => Option(p.getImplementationVersion)).getOrElse("development")
