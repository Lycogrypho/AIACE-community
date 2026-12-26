package it.grypho.scala.aiace
package app

import contract.ControllerKind
import controller.configuration.{Configured, ControllerKinds}

import java.util.ServiceLoader
import scala.jdk.CollectionConverters.*

/** What a controller kind brings to this application beyond its provider (AIACE F_0201): the shipped
 *  documents an entry's `hypothesis` may name - a structural hypothesis of the process, say - and the
 *  kind its entry configures, made ready for the page, and that entry itself ([[entries]]). One class with no
 *  parameters per kind that has any, listed in `META-INF/services` beside it and found by [[DemoKinds]]:
 *  [[Controllers]] names no such kind, so one can be left out by leaving out its plug-in. A kind without one runs as
 *  its entry configures it.
 *
 *  @param id the kind's id, as its provider gives it
 */
abstract class DemoKind(val id: String):

  /** A shipped document's text, if this kind ships one of that name: its JSON text, or why it cannot be read.
   *
   *  @param name the name an entry's `hypothesis` gives
   */
  def document(name: String): Option[Either[String, String]]

  /** Its entries for uf-test, as a classpath resource in [[Controllers.File]]'s format, read only while the kind is
   *  installed (AIACE F_0201): none by default. */
  def entries: Option[String] = None

  /** The kind as this application runs it, from its entry: as configured by default.
   *
   *  @param configured the kind the entry configured, with the values the file gives
   *  @return the kind, or why it cannot run
   */
  def prepared(configured: Configured): Either[String, ControllerKind] = Right(configured.kind)

/** The kinds' plug-ins to this application, only those of kinds installed (AIACE F_0201).
 *
 *  @param all the plug-ins, in the kinds' order
 */
final class DemoKinds private (val all: Vector[DemoKind]):

  /** A kind's plug-in, if it has one.
   *
   *  @param id the kind's id
   */
  def get(id: String): Option[DemoKind] = all.find(_.id == id)

  /** A shipped document of any kind, by name: its text, or why there is none.
   *
   *  @param name the name an entry's `hypothesis` gives
   */
  def document(name: String): Either[String, String] =
    all.view.flatMap(_.document(name)).headOption.getOrElse(Left(s"no shipped document '$name'"))

  /** A kind as this application runs it ([[DemoKind.prepared]]).
   *
   *  @param configured the kind the entry configured
   */
  def prepared(configured: Configured): Either[String, ControllerKind] =
    get(configured.kind.id).fold(Right(configured.kind))(_.prepared(configured))

object DemoKinds:

  /** The plug-ins of the installed kinds, in the kinds' order; two of one kind refused.
   *
   *  @param plugins the plug-ins found
   *  @param kinds   the kinds installed: another kind's plug-in is left out
   */
  def of(plugins: Seq[DemoKind], kinds: ControllerKinds): Either[String, DemoKinds] =
    val twice = plugins.map(_.id).diff(plugins.map(_.id).distinct).distinct
    if twice.nonEmpty then Left(s"two plug-ins of kind ${twice.mkString(", ")}")
    else Right(DemoKinds(kinds.ids.flatMap(id => plugins.find(_.id == id))))

  /** The plug-ins a class loader lists, for the kinds installed.
   *
   *  @param loader the class loader
   *  @param kinds  the kinds installed
   */
  def load(loader: ClassLoader, kinds: ControllerKinds): Either[String, DemoKinds] =
    of(ServiceLoader.load(classOf[DemoKind], loader).iterator.asScala.toVector, kinds)

  /** The plug-ins on this application's class path, for the kinds installed: a clash stops the application. */
  lazy val installed: DemoKinds =
    load(classOf[DemoKind].getClassLoader, ControllerKinds.installed).fold(why => throw IllegalStateException(why), identity)
