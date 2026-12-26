package it.grypho.scala.aiace
package controller
package configuration

import configuration.Json.*

import scala.util.Try

/** A whole configuration file (AIACE F_0166, AIACE DesignNotes 13.11): its contract version, then its controllers' entries. What
 *  only a deployment checks - the PLCs, the capacity, the checksums - is left to it; the demo's file carries, beside
 *  each entry, the `parameterSet` the PLC would send (AIACE decision D14), which a deployment's never does.
 */
object ConfigurationFile:

  /** The key under which the demo's file carries an entry's parameter set. */
  val StandIn: String = "parameterSet"

  /** An entry, with the parameter set the file carries in the PLC's stead, if it does.
   *
   *  @param entry the entry
   *  @param set   its parameter set
   */
  final case class Read(entry: Entry, set: Option[ParameterSet])

  /** The file's top level, or why it is no file of a contract this application reads - a major other than
   *  [[FileFormat.Major]], or a minor newer than [[FileFormat.Minor]], refuses the file before anything else in it is
   *  read.
   *
   *  @param text the file's text
   */
  def root(text: String): Either[Vector[ConfigurationFailure], Map[String, ujson.Value]] =
    for
      o <- Try(ujson.read(text)).toOption.flatMap(_.objOpt).map(_.toMap)
             .toRight(Vector(ConfigurationFailure.Invalid("file", "not a JSON object")))
      v <- str("file", o, "contract")
      _ <- Either.cond(FileFormat.reads(v), (), Vector(ConfigurationFailure.Version(v)))
    yield o

  /** Every entry of the file with its stand-in parameter set, or every failure found.
   *
   *  @param text the file's text
   */
  def read(text: String): Either[Vector[ConfigurationFailure], Vector[Read]] =
    root(text).flatMap(o => list("file", o, "controllers") { (at, v) =>
      obj(at, v).flatMap { e =>
        val set = e.get(StandIn).fold[Json.Read[Option[ParameterSet]]](Right(None))(s => ParameterSet.read(s"$at.$StandIn", s).map(Some(_)))
        (Entry.read(at, ujson.Obj.from(e - StandIn)) & set).map(Read(_, _))
      }
    })
