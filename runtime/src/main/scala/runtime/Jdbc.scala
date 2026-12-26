package it.grypho.scala.aiace
package runtime

import java.nio.file.{Files, Path}
import java.sql.{Connection, Driver, PreparedStatement, ResultSet}
import java.util.Properties
import scala.util.{Try, Using}

/** Opening an embedded database file, as every AIACE store does (AIACE F_0170: the demo's run store among them).
 *  The JDBC driver is the application's: this needs `java.sql` alone.
 */
object Jdbc:

  /** Why a database path is refused, if it is: the path is the JDBC URL's tail, and after `;` H2 reads settings (INIT
   *  runs SQL on connecting), after `?` SQLite does (AIACE F_0100).
   *
   *  @param path the database file
   */
  def refusal(path: Path): Option[String] =
    Option.when(path.toString.exists(c => c == ';' || c == '?'))(
      "a database path may not contain ';' or '?' - the JDBC URL would read what follows as settings")

  /** A connection to a database file, its directories made and its schema created; refused before any file is made
   *  when [[refusal]] refuses the path. The connection is closed if the schema fails: a leaked one kept SQLite's file
   *  locked (AIACE F_0094).
   *
   *  The driver is given, never looked up: `DriverManager` registers a driver class once, under the class loader that
   *  loaded it first, and refuses it to code of another loader - two projects' tests in sbt's JVM, an application
   *  server - with "No suitable driver" (AIACE F_0170).
   *
   *  @param driver  the JDBC driver of `url`
   *  @param url     the JDBC URL of `path`
   *  @param path    the file
   *  @param ddl     the statements that create the schema if absent
   *  @param migrate what brings an older file's schema up to date, after `ddl`
   *  @return the connection, or why it could not be opened
   */
  def connect(driver: Driver, url: String, path: Path, ddl: Vector[String],
              migrate: Connection => Unit = _ => ()): Either[String, Connection] =
    refusal(path).toLeft(()).flatMap { _ =>
      Try {
        Option(path.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
        val c = Option(driver.connect(url, Properties()))
          .getOrElse(throw IllegalArgumentException(s"${driver.getClass.getName} does not accept $url"))
        Try {
          Using.resource(c.createStatement())(s => ddl.foreach(s.execute))
          migrate(c)
        }.failed.foreach { e =>
          c.close()
          throw e
        }
        c
      }.toEither.left.map(e => Option(e.getMessage).getOrElse(e.toString))
    }

/** Statements on one connection (AIACE F_0170): what a store built on [[Jdbc.connect]] runs its SQL through. Not
 *  synchronised: the store serialises its calls.
 */
trait JdbcAccess:

  /** The connection the statements run on. */
  protected def connection: Connection

  /** One statement that changes rows.
   *
   *  @param statement the SQL, with `?` parameters
   *  @param bind      what sets the parameters
   */
  protected def update(statement: String)(bind: PreparedStatement => Unit): Unit =
    Using.resource(connection.prepareStatement(statement)) { p => bind(p); p.executeUpdate(); () }

  /** Every row of a query, each read as it comes.
   *
   *  @param statement the SQL, with `?` parameters
   *  @param bind      what sets the parameters
   *  @param read      what one row gives
   */
  protected def rows[A](statement: String)(bind: PreparedStatement => Unit)(read: ResultSet => A): Vector[A] =
    Using.resource(connection.prepareStatement(statement)) { p =>
      bind(p)
      Using.resource(p.executeQuery())(rs => Iterator.continually(rs.next()).takeWhile(identity).map(_ => read(rs)).toVector)
    }

  /** `body` in one transaction: committed whole, or rolled back and its failure thrown again - any failure, an `Error`
   *  too, since turning auto-commit back on commits what is still open (AIACE F_0237). A rollback that fails is kept as
   *  suppressed by the failure thrown.
   *
   *  @param body the statements
   */
  protected def transaction[A](body: => A): A =
    connection.setAutoCommit(false)
    try
      val a = body
      connection.commit()
      a
    catch case e: Throwable =>
      try connection.rollback()
      catch case r: Exception => e.addSuppressed(r)
      throw e
    finally connection.setAutoCommit(true)
