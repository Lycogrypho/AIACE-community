package it.grypho.scala.aiace
package plantmodel

import java.util.ServiceLoader
import scala.jdk.CollectionConverters.*

/** A source of plant models (AIACE F_0201): the ids it offers, each kind loaded and checked, and the
 *  diagram a kind names. One class with no parameters per source, listed in `META-INF/services` and gathered by
 *  [[PlantModelRegistry]]; the built-in plant models are one ([[BuiltInPlantModels]]), so a plant model can come from a
 *  plug-in without the demo naming it.
 */
abstract class PlantModelProvider:

  /** The plant models it offers, in the order the page lists them. */
  def ids: Vector[String]

  /** One of its plant models, loaded and checked.
   *
   *  @param id the plant model
   *  @return the kind, or every fault of its document
   */
  def load(id: String): Either[Vector[LoadFailure], PlantModelKind]

  /** A diagram one of its plant models names ([[PlantModelKind.diagram]]): its bytes, if it ships it.
   *
   *  @param name the diagram's file name, as the plant model gives it
   */
  def diagram(name: String): Option[Array[Byte]]

/** The plant models shipped with AIACE as a provider ([[PlantModels]]): their documents and diagrams are classpath
 *  resources under `plantmodel/`. */
final class BuiltInPlantModels extends PlantModelProvider:

  def ids: Vector[String] = PlantModels.ids

  def load(id: String): Either[Vector[LoadFailure], PlantModelKind] = PlantModels.load(id)

  def diagram(name: String): Option[Array[Byte]] =
    // A name is a file beside the documents, never a path (AIACE F_0232).
    Option.when(!name.contains('/') && !name.contains('\\') && !name.startsWith("."))(s"/plantmodel/$name")
      .flatMap(path => Option(classOf[BuiltInPlantModels].getResourceAsStream(path)))
      .map(in => try in.readAllBytes() finally in.close())

/** The plant models installed: every provider's, in the providers' order.
 *
 *  @param providers the providers
 */
final class PlantModelRegistry private (val providers: Vector[PlantModelProvider]):

  /** Every plant model's id, in order. */
  def ids: Vector[String] = providers.flatMap(_.ids)

  private def owner(id: String): Option[PlantModelProvider] = providers.find(_.ids.contains(id))

  /** A plant model, loaded and checked.
   *
   *  @param id the plant model
   *  @return the kind, or every fault of its document, or that no provider offers it
   */
  def load(id: String): Either[Vector[LoadFailure], PlantModelKind] =
    owner(id).toRight(Vector(LoadFailure.Malformed(s"no plant model '$id'"))).flatMap(_.load(id))

  /** The diagram a plant model names, from the provider that offers it.
   *
   *  @param id   the plant model
   *  @param name the diagram's file name
   */
  def diagram(id: String, name: String): Option[Array[Byte]] = owner(id).flatMap(_.diagram(name))

object PlantModelRegistry:

  /** The registry of these providers, in this order; an id two of them offer refused.
   *
   *  @param providers the providers
   */
  def of(providers: Seq[PlantModelProvider]): Either[String, PlantModelRegistry] =
    val ids   = providers.flatMap(_.ids)
    val twice = ids.diff(ids.distinct).distinct
    if twice.nonEmpty then Left(s"plant model ${twice.mkString(", ")} offered twice")
    else Right(new PlantModelRegistry(providers.toVector))

  /** The providers a class loader lists, the built-in one first and the others by class name.
   *
   *  @param loader the class loader
   */
  def load(loader: ClassLoader): Either[String, PlantModelRegistry] =
    val found = ServiceLoader.load(classOf[PlantModelProvider], loader).iterator.asScala.toVector
    of(found.sortBy(p => (!p.isInstanceOf[BuiltInPlantModels], p.getClass.getName)))

  /** The plant models on this application's class path: a clash stops the application. */
  lazy val installed: PlantModelRegistry =
    load(classOf[PlantModelProvider].getClassLoader).fold(why => throw IllegalStateException(why), identity)
