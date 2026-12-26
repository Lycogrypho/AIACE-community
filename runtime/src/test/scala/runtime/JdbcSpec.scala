package it.grypho.scala.aiace
package runtime

import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Path}
import java.sql.Connection

class JdbcSpec extends AnyFlatSpec:

  private def temp(): Path = Files.createTempDirectory("aiace-jdbc")
  private def url(p: Path) = s"jdbc:sqlite:${p.toAbsolutePath}"
  private val driver       = org.sqlite.JDBC()

  private final class Store(val connection: Connection) extends JdbcAccess:
    def put(n: Int): Unit = update("INSERT INTO t (n) VALUES (?)")(_.setInt(1, n))
    def all: Vector[Int]  = rows("SELECT n FROM t ORDER BY n")(_ => ())(_.getInt(1))
    def both(a: Int, b: Int): Unit = transaction { put(a); put(b) }
    def halfThen(a: Int, e: Throwable): Unit = transaction { put(a); throw e }

  "A database file" should "be made with its directories and schema (AIACE F_0170)" in {
    val p = temp().resolve("deep").resolve("db.sqlite")
    val c = Jdbc.connect(driver, url(p), p, Vector("CREATE TABLE IF NOT EXISTS t (n INTEGER UNIQUE)"))
    assert(c.isRight && Files.exists(p))
    c.foreach { conn =>
      val s = Store(conn)
      s.put(1)
      assert(s.all == Vector(1))
      conn.close()
    }
  }

  it should "be refused before any file is made when its path carries settings" in {
    val p = temp().resolve("db.sqlite;INIT=x")
    assert(Jdbc.connect(driver, url(p), p, Vector.empty).left.exists(_.contains("may not contain")) && !Files.exists(p))
  }

  it should "close its connection when the schema fails, leaving the file free" in {
    val p = temp().resolve("db.sqlite")
    assert(Jdbc.connect(driver, url(p), p, Vector("CREATE TABLE broken (")).isLeft)
    assert(Jdbc.connect(driver, s"jdbc:h2:file:$p", p, Vector.empty).left.exists(_.contains("does not accept")))
    Files.delete(p)
    assert(!Files.exists(p))
  }

  "A transaction" should "commit whole or not at all" in {
    val p = temp().resolve("db.sqlite")
    Jdbc.connect(driver, url(p), p, Vector("CREATE TABLE IF NOT EXISTS t (n INTEGER UNIQUE)")).foreach { conn =>
      val s = Store(conn)
      s.both(1, 2)
      assert(scala.util.Try(s.both(3, 1)).isFailure)
      assert(s.all == Vector(1, 2))
      conn.close()
    }
  }

  it should "roll back its partial writes on an Error too, and throw it again (AIACE F_0237)" in {
    val p = temp().resolve("db.sqlite")
    Jdbc.connect(driver, url(p), p, Vector("CREATE TABLE IF NOT EXISTS t (n INTEGER UNIQUE)")).foreach { conn =>
      val s     = Store(conn)
      val error = StackOverflowError("deep")
      val thrown = intercept[StackOverflowError](s.halfThen(1, error))
      assert(thrown eq error)
      assert(s.all.isEmpty && conn.getAutoCommit)
      conn.close()
    }
  }
