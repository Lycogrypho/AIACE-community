package it.grypho.scala.aiace
package guards

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** What the guards scan and the text they match: the one definition of both (METHODOLOGY 12.3).
 *
 *  Three copies of a scan list drift - in SIGMA whole source trees went unscanned for months - so every
 *  guard of AIACE's sources reads [[mainSources]], and matches against [[codeOnly]], so that prose and
 *  messages never count as code.
 */
object Sources:

  /** A main source file.
   *
   *  @param relative its path from the repository root, `/`-separated, as reports print it
   *  @param text     its content
   */
  final case class SourceFile(relative: String, text: String)

  /** A broken rule, as a guard reports it.
   *
   *  @param file the file's path from the repository root
   *  @param line the 1-based line
   *  @param rule which rule, and what to do instead
   *  @param text the line as written
   */
  final case class Violation(file: String, line: Int, rule: String, text: String):
    override def toString: String = s"$file:$line: $rule - ${text.trim}"

  /** Every `<project>/src/main/scala` under `root`, the platform directories of a cross-project
   *  (`.jvm`, `.js`) included: discovered, not listed, so a project is covered the day it is added.
   *
   *  @param root the repository root
   *  @return the source roots, sorted
   */
  def mainRoots(root: Path): Vector[Path] = roots(root, "main")

  /** Every `<project>/src/test/scala` under `root`, found as [[mainRoots]] finds the main ones.
   *
   *  @param root the repository root
   *  @return the test source roots, sorted
   */
  def testRoots(root: Path): Vector[Path] = roots(root, "test")

  private def roots(root: Path, set: String): Vector[Path] =
    Using.resource(Files.list(root)) { s =>
      s.iterator.asScala.toVector
        .flatMap(p => Vector(p.resolve(s"src/$set/scala"), p.resolve(s".jvm/src/$set/scala"), p.resolve(s".js/src/$set/scala")))
        .filter(Files.isDirectory(_))
        .sortBy(_.toString)
    }

  /** Every `.scala` file under the [[mainRoots]].
   *
   *  @param root the repository root
   *  @return the files, sorted by path
   */
  def mainSources(root: Path): Vector[SourceFile] = scalaFiles(root, mainRoots(root))

  /** Every `.scala` file under the [[testRoots]].
   *
   *  @param root the repository root
   *  @return the files, sorted by path
   */
  def testSources(root: Path): Vector[SourceFile] = scalaFiles(root, testRoots(root))

  private def scalaFiles(root: Path, dirs: Vector[Path]): Vector[SourceFile] =
    dirs.flatMap { dir =>
      Using.resource(Files.walk(dir)) { s =>
        s.iterator.asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(".scala")).toVector.sortBy(_.toString)
      }.map(f => SourceFile(root.relativize(f).toString.replace('\\', '/'), Files.readString(f)))
    }

  /** `text` with comments and the contents of string and character literals replaced by spaces, every
   *  position kept (same length, newlines where they were), and the code inside `${...}` kept.
   *
   *  Textual on purpose: it needs no compiler and works on code that does not compile. Its limits: an
   *  XML literal or a quoted macro (`'{...}`) is read as code.
   *
   *  @param text a Scala source
   *  @return the code alone, position for position
   */
  def codeOnly(text: String): String =
    enum Mode:
      case Code, LineComment, BlockComment, Str, TripleStr, CharLit
    import Mode.*

    val out = StringBuilder(text.length)
    def blank(c: Char): Unit = out += (if c == '\n' then '\n' else ' ')

    var mode       = Code
    var blockDepth = 0
    // Open `${` interpolations, innermost first: the string mode to return to, and the brace depth whose
    // closing `}` ends the interpolation.
    var interp = List.empty[(Mode, Int)]
    var braces = 0
    var i      = 0
    def at(s: String)     = text.startsWith(s, i)
    def charLiteralStarts = i + 2 < text.length && (text(i + 2) == '\'' || text(i + 1) == '\\')

    while i < text.length do
      val c = text(i)
      mode match
        case Code =>
          if at("//") then { mode = LineComment; blank(c); i += 1 }
          else if at("/*") then { mode = BlockComment; blockDepth = 1; out ++= "  "; i += 2 }
          else if at("\"\"\"") then { mode = TripleStr; out ++= "\"\"\""; i += 3 }
          else if c == '"' then { mode = Str; out += c; i += 1 }
          else if c == '\'' && charLiteralStarts then { mode = CharLit; out += c; i += 1 }
          else if c == '{' then { braces += 1; out += c; i += 1 }
          else if c == '}' then
            interp match
              case (back, depth) :: rest if depth == braces => mode = back; interp = rest
              case _                                        => ()
            braces -= 1; out += c; i += 1
          else { out += c; i += 1 }
        case LineComment =>
          if c == '\n' then { mode = Code; out += c } else blank(c)
          i += 1
        case BlockComment =>
          if at("/*") then { blockDepth += 1; out ++= "  "; i += 2 }
          else if at("*/") then
            blockDepth -= 1; out ++= "  "; i += 2
            if blockDepth == 0 then mode = Code
          else { blank(c); i += 1 }
        case Str | TripleStr =>
          val close = if mode == Str then "\"" else "\"\"\""
          if mode == Str && c == '\\' && i + 1 < text.length then { out ++= "  "; i += 2 }
          else if at("${") then
            interp = (mode, braces + 1) :: interp; braces += 1; mode = Code; out ++= "${"; i += 2
          else if at(close) then { mode = Code; out ++= close; i += close.length }
          else if mode == Str && c == '\n' then { mode = Code; out += c; i += 1 } // unterminated: recover
          else { blank(c); i += 1 }
        case CharLit =>
          if c == '\\' && i + 1 < text.length then { out ++= "  "; i += 2 }
          else if c == '\'' then { mode = Code; out += c; i += 1 }
          else { blank(c); i += 1 }
    out.result()
