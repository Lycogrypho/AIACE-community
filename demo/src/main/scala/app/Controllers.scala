package it.grypho.scala.aiace
package app

import contract.*
import controller.configuration.{ConfigurationFailure, ConfigurationFile, Configure, Configured, ControllerKinds, KindProvider}
import controller.pid.{PidConfig, PidKind}

import scala.io.Source
import scala.util.Using

/** The controller kinds this application offers, configured for its plant models (AIACE Q17). The configuration is
 *  the application's, read from a file in the `CM_AC` contract's format (AIACE F_0166, AIACE decision D14): the controller
 *  packages name no plant model, so they can leave as a library (AIACE Q8), and a site's file can be rehearsed on a plant
 *  model.
 */
object Controllers:

  /** uf-test's controllers' file of the open kinds, a classpath resource: the contract's format less the PLC parts
   *  (`plcs`, `plc`, `checksum`, `addresses`), each entry with the `parameterSet` a PLC would send. A kind's plug-in
   *  brings its own entries in a file of the same format ([[DemoKind.entries]], AIACE F_0201). */
  val File: String = "/controller/uf-test.json"

  /** A configuration file's kinds by id, each with the values the file gives, or every failure - one entry a kind.
   *
   *  @param text    the file's text
   *  @param plugins the kinds' plug-ins, whose documents an entry's `hypothesis` names
   */
  def read(text: String, plugins: DemoKinds = DemoKinds.installed): Either[Vector[ConfigurationFailure], Map[String, Configured]] =
    ConfigurationFile.read(text).flatMap { reads =>
      val made = reads.zipWithIndex.map { (r, i) =>
        val at = s"controllers[$i]"
        r.set.toRight(Vector(ConfigurationFailure.Missing(s"$at.${ConfigurationFile.StandIn}", "the parameter set a PLC would send")))
          .flatMap(Configure.kind(at, r.entry, _, plugins.document))
      }
      val kinds    = made.collect { case Right(c) => c.kind.id -> c }
      val failures = made.flatMap(_.left.getOrElse(Vector.empty)) ++ twice("file.controllers", kinds.map(_._1))
      Either.cond(failures.isEmpty, kinds.toMap, failures)
    }

  private def twice(at: String, ids: Seq[String]): Vector[ConfigurationFailure] =
    ids.diff(ids.distinct).distinct.toVector.map(k => ConfigurationFailure.Invalid(at, s"two entries of kind $k"))

  private def resource(path: String): Either[Vector[ConfigurationFailure], String] =
    Option(getClass.getResourceAsStream(path)).map(in => Using.resource(Source.fromInputStream(in, "UTF-8"))(_.mkString))
      .toRight(Vector(ConfigurationFailure.Invalid(path, "not shipped")))

  /** uf-test's kinds: [[File]]'s and those the plug-ins' files configure, each failure placed in its file (AIACE F_0201). A
   *  plug-in only of a kind installed is read, so the application runs with the kinds installed.
   *
   *  @param plugins the kinds' plug-ins
   */
  def configure(plugins: DemoKinds = DemoKinds.installed): Either[Vector[ConfigurationFailure], Map[String, Configured]] =
    val files = File +: plugins.all.flatMap(_.entries)
    val reads = files.map(f => f -> resource(f).flatMap(read(_, plugins)))
    val found = reads.collect { case (_, Right(m)) => m.toVector }.flatten
    val failures = reads.flatMap { case (f, r) => r.left.toOption.toVector.flatten.map(fl => ConfigurationFailure.Invalid(f, fl.message)) } ++
      twice("files", found.map(_._1))
    Either.cond(failures.isEmpty, found.toMap, failures)

  /** uf-test's kinds as [[configure]] reads them: a file that does not configure them stops the application. */
  private lazy val configured: Map[String, Configured] =
    configure().fold(fs => throw IllegalStateException(fs.map(_.message).mkString("; ")), identity)

  /** The PID's configuration for `uf-test` (AIACE F_0111), [[File]]'s PID: the CVs, setpoints, learning point and limits
   *  every kind of the file shares; FT2 held by FCV2 and FT1 by FCV1 - the pairing the identified model's steady gains
   *  measure (relative gains 0.90, Niederlinski index 1.11) - dP's limit overriding the pump, and the pump bringing
   *  FCV2 back to the learning point's 85 %, where it has room both ways (FCV2's gain on FT2 is a ninth of the pump's:
   *  alone it cannot carry a setpoint step). */
  val ufTestPid: PidConfig =
    configured.get("pid").map(_.kind).collect { case PidKind(c) => c }.getOrElse(throw IllegalStateException(s"$File: no PID"))

  /** The kinds by id, as [[configure]] reads them and their plug-ins, when installed, prepare them ([[DemoKinds]],
   *  AIACE F_0201). A kind that cannot run stops the application. */
  val kinds: Map[String, ControllerKind] =
    configured.map((id, c) => id -> DemoKinds.installed.prepared(c).fold(why => throw IllegalStateException(why), identity))

  /** The kinds the page offers (AIACE F_0201): those installed that the files configure, in the kinds' order.
   *
   *  @param installed the kinds installed
   */
  def offered(installed: ControllerKinds = ControllerKinds.installed): Vector[KindProvider] =
    installed.all.filter(p => kinds.contains(p.id))
