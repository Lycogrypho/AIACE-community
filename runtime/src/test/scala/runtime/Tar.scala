package it.grypho.scala.aiace
package runtime

import java.io.{DataInputStream, EOFException, InputStream}
import java.nio.charset.StandardCharsets

/** A tar entry as a test reads it.
 *
 *  Published in aiace-runtime's tests JAR (classifier `tests`): its public signatures stay within a major version.
 *
 *  @param name  its path, without a leading slash
 *  @param uid   its owner's user id
 *  @param mode  its permission bits
 *  @param bytes its content
 */
final case class TarEntry(name: String, uid: Int, mode: Int, bytes: Array[Byte])

/** The entries of a tar stream - ustar headers, as Jib writes them (AIACE F_0177): enough for the images' tests, which the
 *  JDK cannot read otherwise.
 *
 *  Published in aiace-runtime's tests JAR (classifier `tests`): its public signatures stay within a major version.
 */
object Tar:

  private def text(h: Array[Byte], from: Int, size: Int): String =
    String(h, from, size, StandardCharsets.UTF_8).takeWhile(_ != '\u0000')

  private def octal(h: Array[Byte], from: Int, size: Int): Long =
    text(h, from, size).trim.foldLeft(0L)((n, c) => n * 8 + (c - '0'))

  /** Every entry of `in`, read in full, the PAX headers skipped (their long names are not needed here); the stream is
   *  read to the end.
   *
   *  @param in the tar
   */
  def entries(in: InputStream): Vector[TarEntry] =
    val data = DataInputStream(in)
    @annotation.tailrec
    def loop(acc: Vector[TarEntry]): Vector[TarEntry] =
      val header = new Array[Byte](512)
      val read   = try { data.readFully(header); true } catch case _: EOFException => false
      if !read || header.forall(_ == 0) then acc
      else
        val size   = octal(header, 124, 12)
        val bytes  = new Array[Byte](size.toInt)
        data.readFully(bytes)
        data.skipNBytes((512 - size % 512) % 512)
        val prefix = text(header, 345, 155)
        val name   = (if prefix.isEmpty then "" else prefix + "/") + text(header, 0, 100)
        // A PAX extended header ('x', 'g') describes the next entry: not a file of the archive.
        val pax    = header(156) == 'x' || header(156) == 'g'
        if pax then loop(acc)
        else loop(acc :+ TarEntry(name.stripPrefix("/").stripPrefix("./"), octal(header, 108, 8).toInt, octal(header, 100, 8).toInt, bytes))
    loop(Vector.empty)
