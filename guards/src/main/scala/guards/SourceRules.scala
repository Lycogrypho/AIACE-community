package it.grypho.scala.aiace
package guards

import java.nio.file.Path
import scala.annotation.tailrec

import Sources.Violation

/** METHODOLOGY 12.5 as a check that fails: no `Option.get`, no `null`, no `Option` compared with
 *  `== Some(...)` or `== None` in main sources.
 *
 *  The rules are textual, matched on [[Sources.codeOnly]], so comments and messages never count while code
 *  inside an interpolation does:
 *
 *  - `.get` not followed by `(` or an identifier character: `Option.get` and its kin, and also `Map.get`
 *    passed as a function (`flatMap(m.get)`), which is safe - such a line carries `// get-ok: <why>`;
 *  - the keyword `null`: a Java API that demands it is legitimate at the boundary, and that line carries
 *    `// null-ok: <why>`; everything else wraps with `Option(...)`;
 *  - `==` or `!=` against `Some(...)` or `None`, either side: no marker, since `.contains`, `.isEmpty` and
 *    `.isDefined` always say it better;
 *  - the `f` interpolator: it formats with the machine's locale, so on an Italian machine a message read
 *    `gain 0,4216` beside every other number's `0.4216` (AIACE F_0195); `formatLocal(Locale.ROOT, ...)` (the controllers'
 *    `Common.decimal`) says the same in every locale. No marker: the literals are blanked here, so a harmless `f"..."` cannot be told apart.
 *
 *  The fourth rule of 12.5 (no redundant `.toXxx` conversion) needs the static type, so it stays with the
 *  IDE's inspections.
 *
 *  Test sources have one rule of their own: no environment (`sys.env`, `System.getenv`, `sys.props`) inside an
 *  `assert` or `assume`. ScalaTest's macros print the values of the expression that failed, so
 *  `assume(sys.env.contains("X"))` writes the whole environment, secrets included, into the test log - which
 *  happened twice here, the second time on 2026-11-17 (AIACE F_0074). A test takes a `Boolean` first and checks that.
 *  A call is read whole, across lines and into its later argument lists (`assertResult(a)(b)`), and the environment
 *  bound whole to a name (`val env = sys.env`) is refused too, since an assert on the name prints it (AIACE F_0102). Its
 *  limit: the environment passed whole to a helper that asserts is not followed.
 */
object SourceRules:

  private val OptionGet  = """\.get\b(?![\w(])""".r
  private val NullLit    = """\bnull\b""".r
  // `==` / `!=` but not `===` / `!==` / `<=` / `>=`; the reversed form only for a flat `Some(...)`.
  private val OptionEq   = """(?<![=!<>])[=!]=(?!=)\s*(?:Some\s*\(|None\b)|\bNone\s*[=!]=(?!=)|\bSome\s*\([^()]*\)\s*[=!]=(?!=)""".r
  // The `f` prefix of a string literal, whose quotes [[Sources.codeOnly]] keeps.
  private val FInterp    = "\\bf\"".r

  private val Env       = """sys\.env|System\.getenv|sys\.props|System\.getProperties""".r
  // assert, assume and their kin (assertResult, assertThrows, assumeTrue...), up to the first argument list's '('.
  private val CheckCall = """\b(?:assert|assume)\w*\s*\(""".r
  // The environment itself bound to a name, perhaps converted: its reads (`.contains`, `.get(...)`) are not.
  private val EnvAlias  =
    """(?m)\b(?:val|var|def)\s+[\w`]+\s*(?::[^=\n]+)?=\s*(?:sys\.env|sys\.props|System\.getenv\s*(?:\(\s*\))?(?!\s*\()|System\.getProperties\s*(?:\(\s*\))?)(?:\.(?:toMap|toSeq|toVector|toList|view|iterator|asScala)\b)?\s*(?:$|[;})])""".r

  private val EnvRule   = "the environment inside assert / assume (ScalaTest prints it whole, secrets included: check a Boolean val)"
  private val AliasRule = "the environment bound whole to a name (an assert on it prints it whole, unseen here: bind the Boolean)"
  private val GetRule  = "Option.get (use a match, fold, getOrElse or toRight; or mark `// get-ok: <why>`)"
  private val NullRule = "null (wrap with Option(...); or mark `// null-ok: <why>`)"
  private val EqRule   = "Option compared with Some / None (use .contains, .isEmpty, .isDefined)"
  private val FRule    = "the f interpolator (formats in the machine's locale: use .formatLocal(Locale.ROOT, ...))"

  /** The violations in one file.
   *
   *  @param file the file's path, for the report only
   *  @param text its content
   *  @return every violation, in line order; one per rule per line
   */
  def violations(file: String, text: String): Vector[Violation] =
    val original = text.split("\n", -1)
    val code     = Sources.codeOnly(text).split("\n", -1)
    code.indices.toVector.flatMap { i =>
      val src = original(i)
      def flag(found: Boolean, rule: String) = Option.when(found)(Violation(file, i + 1, rule, src))
      flag(OptionGet.findFirstIn(code(i)).isDefined && !src.contains("// get-ok:"), GetRule).toVector ++
        flag(NullLit.findFirstIn(code(i)).isDefined && !src.contains("// null-ok:"), NullRule) ++
        flag(OptionEq.findFirstIn(code(i)).isDefined, EqRule) ++
        flag(FInterp.findFirstIn(code(i)).isDefined, FRule)
    }

  /** The violations of the test sources' rules in one test file.
   *
   *  @param file the file's path, for the report only
   *  @param text its content
   *  @return every violation, in line order
   */
  def testViolations(file: String, text: String): Vector[Violation] =
    val original = text.split("\n", -1)
    val code     = Sources.codeOnly(text)
    val starts   = code.indices.filter(code(_) == '\n').map(_ + 1).prepended(0)
    def lineAt(offset: Int) = starts.lastIndexWhere(_ <= offset)
    def at(offset: Int, rule: String) =
      val i = lineAt(offset)
      Violation(file, i + 1, rule, original(i))
    // A call is read whole, across lines (AIACE F_0102): its argument lists, balanced, from the first '('.
    val inChecks = CheckCall.findAllMatchIn(code).collect { case m if Env.findFirstIn(arguments(code, m.end - 1)).isDefined => at(m.start, EnvRule) }
    val aliases  = EnvAlias.findAllMatchIn(code).map(m => at(m.start, AliasRule))
    (inChecks ++ aliases).toVector.distinctBy(v => (v.line, v.rule)).sortBy(_.line)

  /** A call's argument lists from its first `(` at `open`: that list, balanced across lines, and every list that follows
   *  it on the same line (`assertResult(a)(b)`).
   *
   *  @param code the code, as [[Sources.codeOnly]] gives it
   *  @param open the offset of the first `(`
   *  @return the text of the lists, parentheses included
   */
  private def arguments(code: String, open: Int): String =
    @tailrec def close(i: Int, depth: Int): Int =
      if i >= code.length then code.length
      else code(i) match
        case '(' => close(i + 1, depth + 1)
        case ')' => if depth == 1 then i + 1 else close(i + 1, depth - 1)
        case _   => close(i + 1, depth)
    @tailrec def lists(end: Int): Int =
      val next = code.indexWhere(_ != ' ', end)
      if next >= 0 && code(next) == '(' then lists(close(next, 0)) else end
    code.substring(open, lists(close(open, 0)))

  /** The violations in every main and test source of a repository.
   *
   *  @param root the repository root
   *  @return every violation, by file and line
   */
  def scan(root: Path): Vector[Violation] =
    Sources.mainSources(root).flatMap(f => violations(f.relative, f.text)) ++
      Sources.testSources(root).flatMap(f => testViolations(f.relative, f.text))
