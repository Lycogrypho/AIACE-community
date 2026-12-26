package it.grypho.scala.aiace
package controller
package configuration

import contract.*
import configuration.Json.*

/** What a kind's provider reads its configuration from (AIACE F_0201): the entry, its CVs on the PLC's parameter set, and
 *  the readers of its configuration parameters, each failure placed at `<at>.parameters.<name>`.
 *
 *  @param at    where the entry is in the file, e.g. `controllers[0]`
 *  @param entry the entry
 *  @param cvs   its CVs, on the parameter set's ranges
 *  @param set   the PLC's parameter set, or the demo's in its stead
 */
final class EntryReader(val at: String, val entry: Entry, val cvs: Vector[CvDescriptor], val set: ParameterSet):

  /** The outputs, by alias: the MVs. */
  val mvs: Vector[String] = entry.outputs.map(_.alias)

  /** The CVs' names. */
  val names: Vector[String] = cvs.map(_.name)

  private def p = entry.parameters

  /** A failure of a configuration parameter.
   *
   *  @param name the parameter
   *  @param why  the reason
   */
  def invalid(name: String, why: String): Vector[ConfigurationFailure] = Vector(ConfigurationFailure.Invalid(s"$at.parameters.$name", why))

  /** A configuration's structural problems as failures of the entry's parameters.
   *
   *  @param problems the problems, as the configuration states them
   */
  def structure(problems: Vector[String]): Vector[ConfigurationFailure] = problems.map(ConfigurationFailure.Structure(s"$at.parameters", _))

  /** A number parameter: none when absent, refused when not a number.
   *
   *  @param name the parameter
   */
  def number(name: String): Either[Vector[ConfigurationFailure], Option[Double]] =
    p.get(name).fold[Read[Option[Double]]](Right(None))(v => num(s"$at.parameters.$name", v).map(Some(_)))

  /** An output parameter: none when absent, refused when not one of the outputs.
   *
   *  @param name the parameter
   */
  def output(name: String): Either[Vector[ConfigurationFailure], Option[String]] =
    p.get(name).fold[Read[Option[String]]](Right(None))(v => v.strOpt.filter(mvs.contains).map(Some(_))
      .toRight(invalid(name, s"one of the outputs expected: ${mvs.mkString(", ")}")))

  /** A text parameter, if given as a text.
   *
   *  @param name the parameter
   */
  def text(name: String): Option[String] = p.get(name).flatMap(_.strOpt)

  /** Two reads together: both values, or the failures of both. */
  def both[A, B](a: Either[Vector[ConfigurationFailure], A], b: Either[Vector[ConfigurationFailure], B])
      : Either[Vector[ConfigurationFailure], (A, B)] = a & b

  /** A setting's value with its failures: a setting that fails is left out of the configuration, so that the kind is
   *  still built and every other parameter checked against it.
   *
   *  @param r the read
   */
  def lenient[A](r: Either[Vector[ConfigurationFailure], Option[A]]): (Option[A], Vector[ConfigurationFailure]) =
    r.fold(fs => (None, fs), (_, Vector.empty))

  /** The numbers `<prefix><member>` given, by member; what is not a number is left out.
   *
   *  @param prefix  the parameters' prefix
   *  @param members the members
   */
  def plain(prefix: String, members: Vector[String]): Map[String, Double] =
    members.flatMap(n => p.get(s"$prefix$n").flatMap(_.numOpt).map(n -> _)).toMap

  /** The numbers `<prefix><mv>` given, by MV, with the failures of those that are not numbers.
   *
   *  @param prefix the parameters' prefix
   */
  def numbers(prefix: String): (Map[String, Double], Vector[ConfigurationFailure]) =
    val read = mvs.map(n => n -> lenient(number(s"$prefix$n")))
    (read.flatMap((n, r) => r._1.map(n -> _)).toMap, read.flatMap(_._2._2))
