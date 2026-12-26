package it.grypho.scala.aiace
package guards

import java.nio.file.{Files, Path}

/** A throwaway source tree for the guards' tests: files written under a new temporary directory. */
object TempTree:

  /** Writes the files and returns the tree's root.
   *
   *  @param files each file's path relative to the root, `/`-separated, and its text
   *  @return the root directory
   */
  def apply(files: (String, String)*): Path =
    val root = Files.createTempDirectory("aiace-guards")
    files.foreach { (relative, text) =>
      val path = root.resolve(relative)
      Option(path.getParent).foreach(Files.createDirectories(_))
      Files.writeString(path, text)
    }
    root

  /** The repository's root, found upwards from the working directory (sbt starts at the root, the IDE
   *  may start in the project's directory).
   */
  def repository: Path =
    Iterator.iterate(Option(Path.of("").toAbsolutePath))(_.flatMap(p => Option(p.getParent)))
      .takeWhile(_.isDefined).flatten
      .find(p => Files.isRegularFile(p.resolve("build.sbt")) && Files.isDirectory(p.resolve("guards")))
      .getOrElse(fail("no repository root above the working directory"))

  private def fail(message: String): Nothing = throw IllegalStateException(message)
