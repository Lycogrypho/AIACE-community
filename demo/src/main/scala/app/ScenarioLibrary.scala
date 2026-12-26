package it.grypho.scala.aiace
package app

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.Locale
import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

/** The operator's scenario library (AIACE F_0153): scenarios saved from the page, one `<name>.json` each in a directory
 *  beside the database, read whenever they are listed or played - so a file put there by hand is listed too. A name
 *  is what [[ScenarioLibrary.valid]] admits, so it is a plain file name and never a path.
 *
 *  @param dir the directory; created when the first scenario is saved
 */
final class ScenarioLibrary(val dir: Path):

  private def file(name: String): Path = dir.resolve(s"$name.json")

  /** The scenarios' names, sorted; none when the directory does not exist or cannot be read. */
  def names: Vector[String] =
    if !Files.isDirectory(dir) then Vector.empty
    else Try(Using.resource(Files.list(dir))(_.iterator.asScala.toVector)).getOrElse(Vector.empty)
      .filter(Files.isRegularFile(_)).map(_.getFileName.toString).filter(_.endsWith(".json"))
      .map(_.stripSuffix(".json")).filter(ScenarioLibrary.valid).sorted

  /** A scenario's text, at most [[ScenarioLibrary.MaxBytes]] (AIACE F_0229): a file put there by hand is capped as an
   *  upload is.
   *
   *  @param name its name
   *  @return the text, or why there is none
   */
  def text(name: String): Either[String, String] =
    val none = s"no scenario '$name' in the library"
    for
      _    <- ScenarioLibrary.check(name)
      size <- Try(Files.size(file(name))).toEither.left.map(_ => none)
      _    <- Either.cond(size <= ScenarioLibrary.MaxBytes, (), s"scenario '$name' is over ${ScenarioLibrary.MaxBytes} bytes")
      text <- Try(Files.readString(file(name), UTF_8)).toEither.left.map(_ => none)
    yield text

  private final case class Checked(modified: Long, size: Long, key: Any, outcome: Option[String])

  private val checks = ConcurrentHashMap[String, Checked]()

  /** Every scenario's name and why it does not fit, if it does not (AIACE F_0229): a file is read and checked again only when
   *  its modification time, its size or `key` - what it is checked against - changed since its last check; one that
   *  cannot be read, or over the cap, does not fit. Safe to call from several threads.
   *
   *  @param key   what the check depends on besides the text, compared with `==`
   *  @param check why a text does not fit, if it does not
   */
  def checked(key: Any)(check: String => Option[String]): Vector[(String, Option[String])] =
    val listed = names
    checks.keySet.removeIf(n => !listed.contains(n)): Unit
    listed.map { n =>
      val stamp = Try((Files.getLastModifiedTime(file(n)).toMillis, Files.size(file(n)))).toOption
      val kept  = stamp.flatMap(s => Option(checks.get(n)).filter(c => (c.modified, c.size) == s && c.key == key))
      n -> kept.fold {
        val outcome = text(n).fold(Some(_), check)
        stamp.foreach((m, size) => checks.put(n, Checked(m, size, key, outcome)): Unit)
        outcome
      }(_.outcome)
    }

  /** Saves a scenario, replacing one of the same name whole: written beside it, then moved over it atomically, so a
   *  reader sees the old text or the new, never part of one (AIACE F_0226).
   *
   *  @param name its name
   *  @param text the document
   *  @return nothing, or why it was not saved
   */
  def save(name: String, text: String): Either[String, Unit] =
    ScenarioLibrary.check(name).flatMap(_ => Try {
      Files.createDirectories(dir)
      val written = Files.createTempFile(dir, s".$name-", ".tmp")
      try
        Files.writeString(written, text, UTF_8)
        Files.move(written, file(name), StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      finally Files.deleteIfExists(written): Unit
      ()
    }.toEither.left.map(e => s"the library cannot save '$name': ${e.getMessage}"))

  /** Deletes a scenario.
   *
   *  @param name its name
   *  @return nothing, or why it was not deleted
   */
  def delete(name: String): Either[String, Unit] =
    ScenarioLibrary.check(name)
      .flatMap(_ => Try(Files.deleteIfExists(file(name))).toEither.left.map(e => s"the library cannot delete '$name': ${e.getMessage}"))
      .flatMap(deleted => Either.cond(deleted, (), s"no scenario '$name' in the library"))

/** Naming and placing the library. */
object ScenarioLibrary:

  /** The library's directory, beside the database file. */
  val Directory: String = "scenarios"

  /** The longest name. */
  val MaxName: Int = 64

  /** The largest scenario, bytes: an upload's cap and a library file's (AIACE F_0229). */
  val MaxBytes: Int = 1024 * 1024

  /** Windows' device names, lower case: a file of one of them, whatever its extension, is the device (AIACE F_0226). */
  val Devices: Set[String] = Set("con", "prn", "aux", "nul") ++ (0 to 9).flatMap(i => Vector(s"com$i", s"lpt$i"))

  private def device(name: String): Boolean = Devices(name.toLowerCase(Locale.ROOT))

  private def plain(name: String): Boolean = name.length <= MaxName && name.matches("[A-Za-z0-9][A-Za-z0-9_-]*")

  /** Whether a name is one the library admits: a letter or digit, then letters, digits, `-` and `_`, at most
   *  [[MaxName]] in all, and none of the [[Devices]] in any case.
   *
   *  @param name the name
   */
  def valid(name: String): Boolean = plain(name) && !device(name)

  private def check(name: String): Either[String, Unit] =
    for
      _ <- Either.cond(plain(name), (), s"scenario name '$name': letters, digits, - and _, at most $MaxName, starting with a letter or digit")
      _ <- Either.cond(!device(name), (), s"scenario name '$name': a device name on Windows")
    yield ()

  /** A library name from a file's name: its stem, each character the library does not admit made `-`, cut to
   *  [[MaxName]].
   *
   *  @param fileName the file's name, e.g. `my day.json`
   */
  def nameOf(fileName: String): String =
    val stem = fileName.split("[/\\\\]").lastOption.getOrElse("").stripSuffix(".json")
    stem.map(c => if c.isLetterOrDigit && c < 128 || c == '-' || c == '_' then c else '-').dropWhile(c => c == '-' || c == '_').take(MaxName)

  /** The library beside a database file.
   *
   *  @param database the database file
   */
  def beside(database: Path): ScenarioLibrary =
    val parent = Option(database.toAbsolutePath.normalize.getParent).getOrElse(Path.of(".").toAbsolutePath)
    ScenarioLibrary(parent.resolve(Directory))
