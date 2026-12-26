package it.grypho.scala.aiace
package controller

import contract.*

/** What every controller kind writes the same way (AIACE F_0143): its parameters' specs, the readers of a validated set
 *  of values, the MVs clipped to their ranges. */
private[controller] object Common:

  /** A real parameter.
   *
   *  @param name    its name
   *  @param unit    its unit, empty for none
   *  @param lo      its least value
   *  @param hi      its greatest value
   *  @param default its default
   *  @param what    one line for the user
   */
  def real(name: String, unit: String, lo: Double, hi: Double, default: Double, what: String): ParameterSpec =
    ParameterSpec(name, unit, ParameterKind.Real(lo, hi), ParameterValue.Real(default), what)

  /** An integer parameter.
   *
   *  @param name    its name
   *  @param unit    its unit, empty for none
   *  @param lo      its least value
   *  @param hi      its greatest value
   *  @param default its default
   *  @param what    one line for the user
   */
  def integer(name: String, unit: String, lo: Long, hi: Long, default: Long, what: String): ParameterSpec =
    ParameterSpec(name, unit, ParameterKind.Integer(lo, hi), ParameterValue.Integer(default), what)

  /** A flag parameter.
   *
   *  @param name    its name
   *  @param default its default
   *  @param what    one line for the user
   */
  def flag(name: String, default: Boolean, what: String): ParameterSpec =
    ParameterSpec(name, "", ParameterKind.Flag, ParameterValue.Flag(default), what)

  // Readers of a validated set: each default lives in the schema alone (AIACE F_0059), so a name the schema lacks - a bug,
  // not a user's value - reads as NaN, 0 or false.
  extension (v: ParameterValues)
    /** A real parameter's value, NaN when absent. */
    def number(n: String): Double = v.real(n).getOrElse(Double.NaN)
    /** An integer parameter's value, 0 when absent. */
    def count(n: String): Int = v.integer(n).fold(0)(_.toInt)
    /** A flag parameter's value, false when absent. */
    def on(n: String): Boolean = v.flag(n).contains(true)

  /** The status phase of a controller in [[contract.Mode.Off]] (AIACE F_0163): one spelling for every kind. */
  val Off = "off"

  /** The status message in Off. */
  val OffMessage = "off: the MVs applied are held; nothing is learnt or adapted"

  /** A proposal with each MV whose move from its applied value is below its dead-band held at the applied value
   *  (AIACE F_0164): the PLC would drop the move, so it is not proposed.
   *
   *  @param mvs      the MVs
   *  @param proposal the MVs proposed, by name
   *  @param applied  the MVs applied, by name
   */
  def deadBanded(mvs: Vector[VariableDescriptor], proposal: Values, applied: Values): Values =
    Values(proposal.byName.map { (n, v) =>
      val held = for d <- mvs.find(_.name == n) if d.deadBand > 0; a <- applied.get(n) if math.abs(v - a) < d.deadBand yield a
      n -> held.getOrElse(v)
    })

  /** MVs and CVs under new ranges (AIACE F_0164), each checked as a descriptor: an initial value outside its new range is
   *  brought inside it. With the factor that re-expresses a quality - a fraction of the worst CV's range - in the new
   *  ranges: the largest old / new span of a CV, an upper bound.
   *
   *  @param mvs      the MVs
   *  @param cvs      the CVs
   *  @param mvRanges each MV's new range, by name
   *  @param cvRanges each CV's new range, by name
   *  @return the MVs, the CVs and the factor, or every reason the ranges are refused
   */
  def ranged(mvs: Vector[VariableDescriptor], cvs: Vector[CvDescriptor], mvRanges: Map[String, ValueRange],
             cvRanges: Map[String, ValueRange]): Either[String, (Vector[VariableDescriptor], Vector[CvDescriptor], Double)] =
    val unknown = mvRanges.keys.filterNot(n => mvs.exists(_.name == n)).map(n => s"no MV $n") ++
      cvRanges.keys.filterNot(n => cvs.exists(_.name == n)).map(n => s"no CV $n")
    val newMvs = mvs.map(d => mvRanges.get(d.name).fold(d)(r => d.copy(range = r, initial = math.max(r.lo, math.min(r.hi, d.initial)))))
    val newCvs = cvs.map(c => cvRanges.get(c.name).fold(c)(r => c.copy(range = r)))
    val refused = unknown.toVector.sorted ++
      newMvs.flatMap(d => VariableDescriptor.check(d).left.toOption.map(_.toString)) ++
      newCvs.flatMap(c => CvDescriptor.check(c).left.toOption.map(_.toString))
    val factor = cvs.zip(newCvs).map((o, n) => o.range.span / n.range.span).maxOption.getOrElse(1.0)
    Either.cond(refused.isEmpty, (newMvs, newCvs, factor), refused.mkString("; "))

  /** A number formatted for a message, the same in every locale (AIACE F_0195): Scala's `f` interpolator and `format` use the
   *  machine's, which wrote `0,4216` on an Italian one.
   *
   *  @param pattern a `java.util.Formatter` pattern for one number, e.g. `%.4g`
   *  @param x       the number
   */
  def decimal(pattern: String, x: Double): String = pattern.formatLocal(java.util.Locale.ROOT, x)

  /** MVs as proposed values, each clipped to its range.
   *
   *  @param mvs the MVs
   *  @param v   their values, in the same order
   */
  def clipped(mvs: Vector[VariableDescriptor], v: Vector[Double]): Values =
    Values(mvs.zip(v).map((d, x) => d.name -> math.max(d.range.lo, math.min(d.range.hi, x))).toMap)
