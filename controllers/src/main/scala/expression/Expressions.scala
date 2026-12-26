package it.grypho.scala.aiace
package expression

import it.grypho.scala.leonardo.core.{Environment, _Expression, _Variable}
import it.grypho.scala.leonardo.parser.Parser
import it.grypho.scala.leonardo.scalar.{Sum, compile}

/** The few things AIACE asks of Leonardo's expressions, in one place: the plant model's loader and a
 *  controller's structural hypothesis (AIACE F_0033, AIACE DesignNotes Q50) parse and compile them alike. */
object Expressions:

  /** An empty environment: every name an expression uses is one of the compiled variables. */
  private val NoBindings = Environment()

  /** `text` parsed, or the parser's message.
   *
   *  @param text a Leonardo expression
   *  @return its tree, or why it does not parse
   */
  def parse(text: String): Either[String, _Expression] =
    Parser.parse(text) match
      case Parser.Success(e, _) => Right(e)
      case Parser.Failure(m, _) => Left(m)
      case Parser.Error(m, _)   => Left(m)

  /** Whether Leonardo reads `name` as exactly one variable of that name - not a reserved word (`max`), a
   *  constant (`pi`) or a product of several.
   *
   *  @param name the name
   *  @return whether it parses as that one variable
   */
  def isVariable(name: String): Boolean =
    parse(name).exists {
      case _Variable(n) => n == name
      case _            => false
    }

  /** The names Leonardo never reads as one variable: its reserved words and named constants (`max`, `pi`, `inf`...),
   *  sorted - the list the `CM_AC` contract publishes beside the alias pattern (AIACE F_0158), so SIGMA validates aliases
   *  without copying it. Derived from the parser of the Leonardo in use, so it grows with Leonardo, never by hand.
   */
  val reserved: Vector[String] =
    (Parser.ReservedWords ++ Set("eulergamma", "goldenratio")).filterNot(isVariable).toVector.sorted

  /** Every variable name `e` uses, in order of first appearance.
   *
   *  @param e an expression
   *  @return its free names
   */
  def names(e: _Expression): Vector[String] = e match
    case _Variable(n) => Vector(n)
    case other        => other.children.toVector.flatMap(names).distinct

  /** The size of `e` once names are substituted, measured without substituting (AIACE F_0241): its nodes - a definition
   *  counted at every use, as a walker pays it - saturating far below `Long`'s range, and its depth.
   *
   *  @param e     a parsed expression, so no deeper than Leonardo's limit
   *  @param known the size of each name's definition, its own names already counted
   *  @return the nodes and the depth
   */
  def substitutedSize(e: _Expression, known: Map[String, (Long, Int)]): (Long, Int) = e match
    case _Variable(n) if known.contains(n) => known(n)
    case other =>
      val parts = other.children.map(substitutedSize(_, known))
      (parts.foldLeft(1L)((n, p) => math.min(n + p._1, SizeCap)), 1 + parts.map(_._2).maxOption.getOrElse(0))

  /** Where [[substitutedSize]] stops counting nodes: two such counts still add up within `Long`. */
  private val SizeCap = Long.MaxValue / 4

  /** The additive terms of `e` as written, not expanded: `a - b - c` is three terms, `a * (b + c)` one. What a
   *  residual's terms are measured against when its root is certified (AIACE F_0037).
   *
   *  @param e an expression
   *  @return its terms, at least one
   */
  def terms(e: _Expression): Vector[_Expression] = e match
    case Sum(a, b) => terms(a) ++ terms(b)
    case other     => Vector(other)

  /** `e` compiled over `vars`, read positionally; `None` when Leonardo cannot compile it to a number.
   *
   *  @param e    an expression whose names are all in `vars`
   *  @param vars the variables, in argument order
   *  @return the function of the variables' values, or `None`
   */
  def compiled(e: _Expression, vars: Vector[String]): Option[Array[Double] => Double] =
    compile(e, vars.map(_Variable(_)), NoBindings)
