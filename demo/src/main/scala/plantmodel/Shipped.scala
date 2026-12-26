package it.grypho.scala.aiace
package plantmodel

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import scala.util.Using

/** The definitions shipped as classpath resources, `<folder>/<id>.json` (AIACE F_0232): the plant models, the
 *  scenarios, and the documents the kinds' plug-ins ship. */
object Shipped:

  /** A shipped definition's text: read only for an id of `ids`, so a name from a file or a request never becomes a
   *  path of its own, and decoded as UTF-8 strictly - a text that is not is said, never thrown.
   *
   *  @param folder the resources' folder
   *  @param id     the definition
   *  @param ids    the definitions shipped
   *  @param what   what a definition is called, for the reasons
   *  @return the text, or why there is none
   */
  def text(folder: String, id: String, ids: Vector[String], what: String): Either[String, String] =
    val none = s"no $what '$id'"
    for
      _    <- Either.cond(ids.contains(id), (), none)
      in   <- Option(getClass.getResourceAsStream(s"/$folder/$id.json")).toRight(none)
      text <- Using(in)(s => StandardCharsets.UTF_8.newDecoder().decode(ByteBuffer.wrap(s.readAllBytes())).toString).toEither
                .left.map(e => s"$what '$id' is not UTF-8 text: ${Option(e.getMessage).getOrElse(e.toString)}")
    yield text
