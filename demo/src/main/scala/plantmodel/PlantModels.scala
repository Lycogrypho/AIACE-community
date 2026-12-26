package it.grypho.scala.aiace
package plantmodel

/** The plant models shipped with AIACE, as classpath resources `plantmodel/<id>.json` (the diagram
 *  beside each). `checkDefinitions` holds this list to the files actually shipped.
 */
object PlantModels:

  /** The identifiers of the built-in plant models, in the order the UI lists them. */
  val ids: Vector[String] = Vector("uf-test")

  /** A built-in document's text.
   *
   *  @param id the plant model
   *  @return the JSON, or why there is none
   */
  def text(id: String): Either[Vector[LoadFailure], String] =
    Shipped.text("plantmodel", id, ids, "built-in plant model").left.map(why => Vector(LoadFailure.Malformed(why)))

  /** A built-in plant model kind, loaded and checked.
   *
   *  @param id the plant model
   *  @return the kind, or every fault of its document
   */
  def load(id: String): Either[Vector[LoadFailure], EquationKind] =
    text(id).flatMap(EquationKind.load)
