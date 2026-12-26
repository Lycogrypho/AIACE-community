package it.grypho.scala.aiace
package controller
package configuration

import contract.*

import java.util.ServiceLoader
import scala.jdk.CollectionConverters.*

/** A kind's least sample time, seconds (AIACE F_0159, AIACE DesignNotes 13.6): by default, and where a parameter's value changes
 *  it.
 *
 *  @param default the least Ts
 *  @param by      the least Ts by parameter, then by its value
 */
final case class MinimumTs(default: Double, by: Map[String, Map[String, Double]] = Map.empty):
  /** As `kinds.json` writes it: `{"default": 1, "design": {"c": 3}}`. */
  def json: ujson.Obj =
    val o = ujson.Obj("default" -> default)
    by.toVector.sortBy(_._1).foreach((p, vs) => o(p) = ujson.Obj.from(vs.toVector.sortBy(_._1).map((v, ts) => v -> ujson.Num(ts))))
    o

/** The placeholder members a kind's `kinds.json` schema is rendered on (AIACE F_0165): a CV `cv` on an input `pv`, an MV
 *  `mv`, and a second MV `spare` where a structure needs one. */
object Placeholders:

  /** The placeholder members' names. */
  val names: Set[String] = Set("cv", "mv", "spare", "pv")

  /** The placeholder setpoint CV. */
  val cv: CvDescriptor = CvDescriptor("cv", "", ValueRange(0, 1), CvKind.Setpoint, Map("pv" -> 1.0))

/** How a kind reads what an entry's `hypothesis` names (AIACE F_0173, AIACE F_0038), the kind's own document: a structural
 *  hypothesis of the process, say.
 *
 *  @param required whether an entry must name one
 *  @param carries  what the kind carries, as a refusal lists the kinds that carry one: "<kind> (its <document>)"
 *  @param missing  the refusal of an entry that names none when one is required
 */
abstract class HypothesisReader(val required: Boolean, val carries: String, val missing: String):

  /** The kind carrying the document, or every failure of the document.
   *
   *  @param at   where the entry is in the file
   *  @param e    the entry
   *  @param kind the kind the entry configured
   *  @param name the name the entry gives
   *  @param text the document's text
   */
  def read(at: String, e: Entry, kind: ControllerKind, name: String, text: String): Either[Vector[ConfigurationFailure], ControllerKind]

  /** The failures of the entry's `hypothesisNames` for this kind, whatever the document: none by default.
   *
   *  @param at where the entry is in the file
   *  @param e  the entry
   */
  def names(at: String, e: Entry): Vector[ConfigurationFailure] = Vector.empty

  /** As `kinds.json` writes it. */
  def label: String = if required then "required" else "optional"

/** A controller kind as the configuration knows it (AIACE F_0201): everything a file's entry of the
 *  kind needs to become a configured kind, and everything `kinds.json` says of it. Each kind brings one, a class with
 *  no parameters listed in `META-INF/services` beside it, found by [[ControllerKinds]]: no other code names a kind, so a
 *  kind can be left out by leaving out its provider.
 *
 *  @param id    the kind's id, as a file's `kind` names it
 *  @param order its place among the kinds: in `kinds.json` and the page's selector
 */
abstract class KindProvider(val id: String, val order: Int):

  /** The kind's short name, as the page's selector shows it. */
  def label: String

  /** The kind an entry configures, the configuration parameters it consumed, and their failures - the kind built
   *  without the settings that failed.
   *
   *  @param r the entry, its CVs and the readers of its parameters
   */
  def build(r: EntryReader): (ControllerKind, Set[String], Vector[ConfigurationFailure])

  /** The kind's configuration parameters on a configuration of `mvs` and `cvs` ([[Settings]]): none by default.
   *
   *  @param mvs the outputs, by alias
   *  @param cvs the CVs
   */
  def settings(mvs: Vector[String], cvs: Vector[CvDescriptor]): Vector[ParameterSpec] = Vector.empty

  /** Its structural rules (AIACE F_0234): none by default. */
  def rules: Vector[KindRule] = Vector.empty

  /** How it reads an entry's `hypothesis`, if it carries one: none by default, and an entry naming one is refused. */
  def hypothesis: Option[HypothesisReader] = None

  /** The kind on its placeholder configuration ([[Placeholders]]), which `kinds.json` renders. */
  def placeholder: ControllerKind

  /** The choices whose options the configuration makes, by template: what the options are, in words. None by default. */
  def derived: Map[String, String] = Map.empty

  /** Its declared least sample time (AIACE F_0159): none for a kind that computes nothing. */
  def minimumTs: Option[MinimumTs] = None

  /** The event kinds only this kind emits, beside the open [[contract.EventKind]]: none by default. */
  def events: Vector[EventType] = Vector.empty

/** The controller kinds installed: their providers, in order.
 *
 *  @param all the providers, by [[KindProvider.order]], then id
 */
final class ControllerKinds private (val all: Vector[KindProvider]):

  /** The kinds' ids, in order. */
  def ids: Vector[String] = all.map(_.id)

  /** A kind's provider.
   *
   *  @param id the kind's id
   */
  def get(id: String): Option[KindProvider] = all.find(_.id == id)

  /** These kinds but `id`: what an installation without that provider sees.
   *
   *  @param id the kind left out
   */
  def without(id: String): ControllerKinds = new ControllerKinds(all.filterNot(_.id == id))

/** Finding the kinds' providers. */
object ControllerKinds:

  /** `providers` in their order, or a refusal when two share an id: a packaging error, one of them unreachable.
   *
   *  @param providers the providers
   */
  def of(providers: Seq[KindProvider]): Either[String, ControllerKinds] =
    val clashes = providers.groupBy(_.id).toVector.filter(_._2.size > 1).sortBy(_._1)
    if clashes.nonEmpty then
      Left(clashes.map((id, ps) => s"kind '$id' is provided by ${ps.map(_.getClass.getName).mkString(" and ")}").mkString("; "))
    else Right(new ControllerKinds(providers.toVector.sortBy(p => (p.order, p.id))))

  /** The providers `loader` can see, through `java.util.ServiceLoader`.
   *
   *  @param loader the class loader searched
   */
  def load(loader: ClassLoader): Either[String, ControllerKinds] =
    val found = ServiceLoader.load(classOf[KindProvider], loader).iterator.asScala.toVector
    if found.isEmpty then Left("no controller kind is installed (META-INF/services lists none)") else of(found)

  /** Every kind on the class path, loaded once. Two providers of one id stop it: a packaging error is not something a
   *  run can recover from. */
  lazy val installed: ControllerKinds =
    load(classOf[KindProvider].getClassLoader).fold(why => throw IllegalStateException(why), identity)
