package it.grypho.scala.aiace
package runtime

import java.io.ByteArrayInputStream
import java.nio.file.{Files, Path}
import java.util.zip.GZIPInputStream
import scala.util.Using

/** A container image as the tar Jib writes for this machine (AIACE F_0177): its manifest, its configuration, its layers.
 *
 *  Published in aiace-runtime's tests JAR (classifier `tests`): its public signatures stay within a major version.
 *
 *  @param tar the image's tar
 */
final class ImageTar(tar: Path):

  private lazy val files: Map[String, Array[Byte]] =
    Using.resource(Files.newInputStream(tar))(in => Tar.entries(in).map(e => e.name -> e.bytes).toMap)

  private def json(name: String): ujson.Value = ujson.read(files.getOrElse(name, Array.emptyByteArray))

  private lazy val manifest = json("manifest.json")(0)

  /** The image's configuration: `config` (entrypoint, arguments, environment, user, ports, labels), `architecture`,
   *  `os`. */
  lazy val config: ujson.Value = json(manifest("Config").str)

  /** The last `n` layers, the image's own on the base's, each its entries.
   *
   *  @param n how many
   */
  def last(n: Int): Vector[Vector[TarEntry]] =
    manifest("Layers").arr.map(_.str).takeRight(n).toVector.map(l =>
      Tar.entries(GZIPInputStream(ByteArrayInputStream(files.getOrElse(l, Array.emptyByteArray)))))
