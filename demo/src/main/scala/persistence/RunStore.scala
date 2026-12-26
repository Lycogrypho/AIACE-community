package it.grypho.scala.aiace
package persistence

import contract.*
import runtime.SampleRow

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.sql.{Connection, Statement}
import java.time.Instant
import scala.util.{Try, Using}

/** The database engines a user chooses between at start-up (AIACE Q22): both embedded, one file each. */
enum Engine:
  /** SQLite through `org.xerial:sqlite-jdbc`: one file any SQLite tool opens. */
  case Sqlite
  /** H2 through `com.h2database:h2`, pure Java: the file is `<path>.mv.db`. */
  case H2

/** Why the store could not do what was asked. */
enum StoreFailure:
  /** The database could not be opened or its schema created. */
  case Open(detail: String)
  /** A statement failed. */
  case Sql(detail: String)
  /** No run of that id. */
  case NoRun(id: Long)
  /** The database fell behind the run: cycles dropped, or the last writes unfinished at the stop (AIACE F_0140). */
  case Behind(detail: String)
  /** Columns a run does not record (AIACE F_0034). */
  case NoColumn(names: Vector[String])

/** What the `run` row records of a run.
 *
 *  @param plantModelId   the plant model's id
 *  @param controllerId   the controller kind's id, if one is bound
 *  @param parametersJson the plant model's parameters, as JSON
 *  @param seed           the run's seed
 *  @param ts             its sample time, in seconds
 */
final case class RunMeta(plantModelId: String, controllerId: Option[String], parametersJson: String, seed: Long, ts: Double)

/** A recorded variable, so the tables need nothing else to be read (AIACE O14).
 *
 *  @param name  its name
 *  @param kind  MV, PV or SP
 *  @param unit  its unit
 *  @param range its physical range
 */
final case class VariableRow(name: String, kind: String, unit: String, range: ValueRange)

/** A recorded run, as a list shows it.
 *
 *  @param id           its id
 *  @param startedAt    when it started, ISO-8601 UTC
 *  @param plantModelId its plant model
 *  @param controllerId the controller kind's id, if one was bound
 *  @param cycles       the cycles it recorded, from its first to its last
 *  @param scenario     the first scenario it played, if any (AIACE F_0034)
 */
final case class RunSummary(id: Long, startedAt: String, plantModelId: String, controllerId: Option[String] = None,
                            cycles: Long = 0, scenario: Option[String] = None)

/** Chosen variables of a recorded run, by cycle, one cycle in `every` kept (AIACE F_0034).
 *
 *  @param run     the run
 *  @param every   one cycle kept in so many
 *  @param columns the columns asked for, named as the CSV's headers, with their variables
 *  @param cycles  the cycles kept, counted from the run's first
 *  @param values  per column, its true value at each kept cycle; none where the cycle recorded none
 */
final case class Series(run: Long, every: Long, columns: Vector[(String, VariableRow)], cycles: Vector[Long],
                        values: Vector[Vector[Option[Double]]])

/** Where runs are recorded (AIACE DesignNotes Q22, AIACE Q39): plain tables any SQL tool reads, the same on both engines.
 *  Every method answers a failure as a value. Safe to call from several threads.
 */
trait RunStore:

  /** A new run, with its variables.
   *
   *  @param meta      what the run row records
   *  @param variables its variables, in the order the CSV lists them
   *  @return the run's id
   */
  def startRun(meta: RunMeta, variables: Vector[VariableRow]): Either[StoreFailure, Long]

  /** Samples of a run, in one transaction.
   *
   *  @param run     the run
   *  @param samples the samples
   */
  def append(run: Long, samples: Vector[SampleRow]): Either[StoreFailure, Unit]

  /** An event of a run.
   *
   *  @param run   the run
   *  @param cycle the cycle it preceded or happened in
   *  @param e     the event
   */
  def event(run: Long, cycle: Long, e: Event): Either[StoreFailure, Unit]

  /** A model a controller identified or swapped in.
   *
   *  @param run          the run
   *  @param cycle        the cycle
   *  @param controllerId the controller kind
   *  @param json         the model, in the kind's format
   *  @param quality      its quality, e.g. a prediction error as a fraction of range; none if not measured (NULL)
   */
  def model(run: Long, cycle: Long, controllerId: String, json: ujson.Value, quality: Option[Double]): Either[StoreFailure, Unit]

  /** Marks a run ended.
   *
   *  @param run the run
   */
  def endRun(run: Long): Either[StoreFailure, Unit]

  /** A run as a wide CSV: one row per cycle, a column per variable and per transmitted value.
   *
   *  @param run the run
   *  @param to  the file to write
   */
  def exportCsv(run: Long, to: Path): Either[StoreFailure, Unit]

  /** Every recorded run, oldest first. */
  def runs: Either[StoreFailure, Vector[RunSummary]]

  /** Chosen variables of a run, read from the result set one cycle at a time, one cycle kept in as many as hold
   *  the run within `points` (AIACE F_0034).
   *
   *  @param run     the run
   *  @param columns the columns, named as the CSV's headers (`RunStore.column`)
   *  @param points  the most cycles the series keeps, at least 1
   */
  def series(run: Long, columns: Vector[String], points: Int): Either[StoreFailure, Series]

  /** How many samples a run holds. */
  def sampleCount(run: Long): Either[StoreFailure, Long]

  /** How many events a run holds. */
  def eventCount(run: Long): Either[StoreFailure, Long]

  /** The engine and file, as the UI names the database, e.g. `Sqlite aiace.sqlite`. */
  def describe: String

  /** Closes the database. */
  def close(): Unit

/** Opening a store. */
object RunStore:

  /** A variable's column in the CSV and in a series: its name, `<cv>_sp` for a setpoint, so a CV's setpoint and its
   *  PV of the same name stay apart (AIACE F_0066).
   *
   *  @param name its name
   *  @param kind MV, PV or SP
   */
  def column(name: String, kind: String): String = if kind == "SP" then s"${name}_sp" else name

  /** The JDBC URL of a database file.
   *
   *  @param engine the engine
   *  @param path   the file; for H2 the path without `.mv.db`, which H2 appends
   */
  def url(engine: Engine, path: Path): String = engine match
    case Engine.Sqlite => s"jdbc:sqlite:${path.toAbsolutePath}"
    case Engine.H2     => s"jdbc:h2:file:${path.toAbsolutePath.toString.replace('\\', '/')}"

  /** An engine's JDBC driver: given to every connection, never looked up through `DriverManager` (AIACE F_0170).
   *
   *  @param engine the engine
   */
  def driver(engine: Engine): java.sql.Driver = engine match
    case Engine.Sqlite => org.sqlite.JDBC()
    case Engine.H2     => org.h2.Driver()

  /** A store on a database file, its schema created if new.
   *
   *  @param engine the engine
   *  @param path   the file
   *  @return the store, or why it cannot be opened
   */
  def open(engine: Engine, path: Path): Either[StoreFailure, RunStore] =
    // The path's refusal (AIACE F_0100), the directories and the schema are runtime.Jdbc's, every AIACE store's (AIACE F_0170).
    runtime.Jdbc.connect(driver(engine), url(engine, path), path, Schema.ddl(engine), Schema.migrate)
      .map(c => JdbcStore(c, s"$engine $path"))
      .left.map(e => StoreFailure.Open(s"$engine at $path: $e"))

/** The schema, the same on both engines but for the id column (AIACE DesignNotes Q39). */
private object Schema:

  // BIGINT, DOUBLE PRECISION and VARCHAR rather than AIACE Q22's INTEGER, REAL and TEXT: in H2 REAL is single
  // precision and TEXT a CLOB, which cannot be indexed; SQLite gives these names the same storage classes as
  // AIACE Q22's (integer, real, text), so the files read the same. The id column is the one engine difference.
  def ddl(engine: Engine): Vector[String] =
    val id = engine match
      case Engine.Sqlite => "id INTEGER PRIMARY KEY AUTOINCREMENT"
      case Engine.H2     => "id BIGINT GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY"
    Vector(
      s"""CREATE TABLE IF NOT EXISTS run ($id, started_at VARCHAR, ended_at VARCHAR, plant_model_id VARCHAR,
         |controller_id VARCHAR, parameters_json VARCHAR, seed BIGINT, ts DOUBLE PRECISION, notes VARCHAR)""".stripMargin,
      """CREATE TABLE IF NOT EXISTS variable (run_id BIGINT, position BIGINT, name VARCHAR, kind VARCHAR, unit VARCHAR,
        |range_lo DOUBLE PRECISION, range_hi DOUBLE PRECISION)""".stripMargin,
      """CREATE TABLE IF NOT EXISTS sample (run_id BIGINT, cycle BIGINT, plant_time DOUBLE PRECISION, name VARCHAR,
        |true_value DOUBLE PRECISION, transmitted_value DOUBLE PRECISION, kind VARCHAR)""".stripMargin,
      """CREATE TABLE IF NOT EXISTS event (run_id BIGINT, cycle BIGINT, source VARCHAR, kind VARCHAR, message VARCHAR,
        |payload_json VARCHAR)""".stripMargin,
      """CREATE TABLE IF NOT EXISTS model (run_id BIGINT, cycle BIGINT, controller_id VARCHAR, model_json VARCHAR,
        |quality DOUBLE PRECISION)""".stripMargin,
      "CREATE INDEX IF NOT EXISTS sample_by_cycle ON sample (run_id, cycle)",
      "CREATE INDEX IF NOT EXISTS sample_by_name ON sample (run_id, name)")

  /** A database written before `sample.kind` (AIACE F_0066) gains the column, and its rows their kinds: a setpoint row is
   *  the one without a transmitted value among those named like an SP of its run (MVs and PVs always have one), and
   *  every other row takes the kind of the MV or PV of its name - unique among MVs and PVs. Nothing for a database
   *  that has the column. The column is added last, so it stands where a new database has it.
   *
   *  @param c the connection
   */
  def migrate(c: Connection): Unit =
    val hasKind = Using.resource(c.createStatement())(s => Try(s.executeQuery("SELECT kind FROM sample WHERE 1 = 0").close()).isSuccess)
    if !hasKind then
      Using.resource(c.createStatement()) { s =>
        Vector(
          "ALTER TABLE sample ADD COLUMN kind VARCHAR",
          """UPDATE sample SET kind = 'SP' WHERE kind IS NULL AND transmitted_value IS NULL AND EXISTS
            |(SELECT 1 FROM variable v WHERE v.run_id = sample.run_id AND v.name = sample.name AND v.kind = 'SP')""".stripMargin,
          """UPDATE sample SET kind = (SELECT MIN(v.kind) FROM variable v WHERE v.run_id = sample.run_id AND v.name = sample.name
            |AND v.kind <> 'SP') WHERE kind IS NULL""".stripMargin).foreach(s.execute)
      }

/** The JDBC store; one connection, every call serialised on it.
 *
 *  @param c        the connection
 *  @param describe the engine and file
 */
private final class JdbcStore(c: Connection, val describe: String) extends RunStore, runtime.JdbcAccess:

  protected def connection: Connection = c

  private def sql[A](body: => A): Either[StoreFailure, A] = synchronized {
    Try(body).toEither.left.map(e => StoreFailure.Sql(Option(e.getMessage).getOrElse(e.toString)))
  }

  private def exists(run: Long): Boolean = rows("SELECT id FROM run WHERE id = ?")(_.setLong(1, run))(_.getLong(1)).nonEmpty

  def startRun(meta: RunMeta, variables: Vector[VariableRow]): Either[StoreFailure, Long] = sql {
    transaction {
      val id = Using.resource(c.prepareStatement(
        "INSERT INTO run (started_at, plant_model_id, controller_id, parameters_json, seed, ts) VALUES (?, ?, ?, ?, ?, ?)",
        Statement.RETURN_GENERATED_KEYS)) { p =>
        p.setString(1, Instant.now().toString)
        p.setString(2, meta.plantModelId)
        p.setString(3, meta.controllerId.getOrElse(""))
        p.setString(4, meta.parametersJson)
        p.setLong(5, meta.seed)
        p.setDouble(6, meta.ts)
        p.executeUpdate()
        Using.resource(p.getGeneratedKeys)(k => if k.next() then k.getLong(1) else throw IllegalStateException("no run id"))
      }
      Using.resource(c.prepareStatement("INSERT INTO variable VALUES (?, ?, ?, ?, ?, ?, ?)")) { p =>
        variables.zipWithIndex.foreach { (v, i) =>
          p.setLong(1, id); p.setLong(2, i.toLong); p.setString(3, v.name); p.setString(4, v.kind); p.setString(5, v.unit)
          p.setDouble(6, v.range.lo); p.setDouble(7, v.range.hi); p.addBatch()
        }
        p.executeBatch()
      }
      id
    }
  }

  def append(run: Long, samples: Vector[SampleRow]): Either[StoreFailure, Unit] = sql {
    transaction {
      Using.resource(c.prepareStatement(
        "INSERT INTO sample (run_id, cycle, plant_time, name, true_value, transmitted_value, kind) VALUES (?, ?, ?, ?, ?, ?, ?)")) { p =>
        samples.foreach { s =>
          p.setLong(1, run); p.setLong(2, s.cycle); p.setDouble(3, s.time); p.setString(4, s.name)
          p.setDouble(5, s.value)
          s.transmitted match
            case Some(v) => p.setDouble(6, v)
            case None    => p.setNull(6, java.sql.Types.DOUBLE)
          p.setString(7, s.kind)
          p.addBatch()
        }
        p.executeBatch()
        ()
      }
    }
  }

  def event(run: Long, cycle: Long, e: Event): Either[StoreFailure, Unit] = sql {
    update("INSERT INTO event VALUES (?, ?, ?, ?, ?, ?)") { p =>
      p.setLong(1, run); p.setLong(2, cycle); p.setString(3, e.source.toString); p.setString(4, e.kind)
      p.setString(5, e.message); p.setString(6, e.detail.render())
    }
  }

  def model(run: Long, cycle: Long, controllerId: String, json: ujson.Value, quality: Option[Double]): Either[StoreFailure, Unit] = sql {
    update("INSERT INTO model VALUES (?, ?, ?, ?, ?)") { p =>
      p.setLong(1, run); p.setLong(2, cycle); p.setString(3, controllerId); p.setString(4, json.render())
      quality.fold(p.setNull(5, java.sql.Types.DOUBLE))(p.setDouble(5, _))
    }
  }

  def endRun(run: Long): Either[StoreFailure, Unit] = sql {
    update("UPDATE run SET ended_at = ? WHERE id = ?") { p => p.setString(1, Instant.now().toString); p.setLong(2, run) }
  }

  def exportCsv(run: Long, to: Path): Either[StoreFailure, Unit] =
    sql(exists(run)).flatMap(found => if !found then Left(StoreFailure.NoRun(run)) else sql {
      val vars = rows("SELECT name, kind FROM variable WHERE run_id = ? ORDER BY position")(_.setLong(1, run))(
        rs => (rs.getString(1), rs.getString(2)))
      // A value is keyed by name and kind: a CV's setpoint may share its PV's name (AIACE F_0066). A setpoint's column is
      // `<cv>_sp`, so no two columns share a header.
      val header = Vector("cycle", "plant_time") ++ vars.flatMap { (n, k) =>
        if k == "SP" then Vector(RunStore.column(n, k)) else Vector(n, s"${n}_transmitted")
      }
      Using.resource(Files.newBufferedWriter(to, StandardCharsets.UTF_8)) { w =>
        w.write(header.mkString(",")); w.newLine()
        def flush(cycle: Long, time: Double, values: Map[(String, String), (Double, Option[Double])]): Unit =
          val cells = vars.flatMap { (n, k) =>
            val (v, tx) = values.get((n, k)).fold(("", ""))((a, b) => (a.toString, b.fold("")(_.toString)))
            if k == "SP" then Vector(v) else Vector(v, tx)
          }
          w.write((Vector(cycle.toString, time.toString) ++ cells).mkString(",")); w.newLine()
        Using.resource(c.prepareStatement(
          "SELECT cycle, plant_time, name, kind, true_value, transmitted_value FROM sample WHERE run_id = ? ORDER BY cycle")) { p =>
          p.setLong(1, run)
          Using.resource(p.executeQuery()) { rs =>
            val samples = Iterator.continually(rs.next()).takeWhile(identity).map { _ =>
              // wasNull speaks of the column read last: the transmitted value's, read first (it read the true value's,
              // so a missing transmitted value was written 0.0 - AIACE F_0100).
              val tx          = rs.getDouble(6)
              val transmitted = Option.when(!rs.wasNull())(tx)
              (rs.getLong(1), rs.getDouble(2), (rs.getString(3), rs.getString(4)), (rs.getDouble(5), transmitted))
            }
            // Ordered by cycle: a cycle's row is written when the next begins - one cycle in memory, never the run
            // (AIACE F_0100).
            type Pending = Option[(Long, Double, Map[(String, String), (Double, Option[Double])])]
            samples.foldLeft(Option.empty: Pending) {
              case (Some((cycle, time, values)), (c, _, key, v)) if c == cycle => Some((cycle, time, values + (key -> v)))
              case (pending, (c, t, key, v)) =>
                pending.foreach((cycle, time, values) => flush(cycle, time, values))
                Some((c, t, Map(key -> v)))
            }.foreach((cycle, time, values) => flush(cycle, time, values))
          }
        }
      }
    })

  def runs: Either[StoreFailure, Vector[RunSummary]] = sql {
    // A run's scenario is the name its first scenario event carries (Runner); the events are few, read in one query.
    val scenarios = rows("SELECT run_id, payload_json FROM event WHERE kind = 'scenario' ORDER BY run_id, cycle")(_ => ())(
      rs => (rs.getLong(1), Option(rs.getString(2))))
      .groupMapReduce(_._1)(_._2)((first, _) => first)
      .view.mapValues(_.flatMap(j => Try(ujson.read(j)).toOption.flatMap(_.objOpt).flatMap(_.get("name")).flatMap(_.strOpt)))
      .toMap
    rows("""SELECT r.id, r.started_at, r.plant_model_id, r.controller_id,
           |(SELECT MAX(s.cycle) - MIN(s.cycle) + 1 FROM sample s WHERE s.run_id = r.id) FROM run r ORDER BY r.id""".stripMargin)(
      _ => ())(rs => RunSummary(rs.getLong(1), rs.getString(2), rs.getString(3), Option(rs.getString(4)).filter(_.nonEmpty),
                                rs.getLong(5), scenarios.get(rs.getLong(1)).flatten))
  }

  def series(run: Long, columns: Vector[String], points: Int): Either[StoreFailure, Series] =
    val asked = columns.distinct
    for
      found <- sql(exists(run))
      _     <- Either.cond(found, (), StoreFailure.NoRun(run))
      vars  <- sql(rows("SELECT name, kind, unit, range_lo, range_hi FROM variable WHERE run_id = ? ORDER BY position")(
                 _.setLong(1, run))(rs => VariableRow(rs.getString(1), rs.getString(2), rs.getString(3),
                                                      ValueRange(rs.getDouble(4), rs.getDouble(5)))))
      byColumn = vars.map(v => RunStore.column(v.name, v.kind) -> v).toMap
      _     <- Either.cond(asked.forall(byColumn.contains), (), StoreFailure.NoColumn(asked.filterNot(byColumn.contains)))
      span  <- sql(rows("SELECT MIN(cycle), MAX(cycle) FROM sample WHERE run_id = ?")(_.setLong(1, run)) { rs =>
                 val first = rs.getLong(1)
                 Option.when(!rs.wasNull())((first, rs.getLong(2)))
               }.headOption.flatten)
      chosen = asked.map(c => c -> byColumn(c))
      series <- span.fold[Either[StoreFailure, Series]](Right(Series(run, 1, chosen, Vector.empty, chosen.map(_ => Vector.empty))))(
                  (first, last) => sql(kept(run, chosen, first, math.max(1L, (last - first + points) / math.max(1, points)))))
    yield series

  /** A series' cycles, ordered by cycle, folded one cycle at a time: the result set never whole in memory, only the
   *  kept cycles (AIACE F_0100).
   */
  private def kept(run: Long, chosen: Vector[(String, VariableRow)], first: Long, every: Long): Series =
    val keys    = chosen.map((_, v) => (v.name, v.kind))
    val names   = keys.map(_._1).distinct
    val cycles  = Vector.newBuilder[Long]
    val columns = keys.map(_ => Vector.newBuilder[Option[Double]])
    def flush(cycle: Long, values: Map[(String, String), Double]): Unit =
      cycles += cycle - first
      keys.zip(columns).foreach((k, b) => b += values.get(k))
    if names.nonEmpty then
      Using.resource(c.prepareStatement(
        // The two numbers are written into the statement: H2 cannot type a parameter in arithmetic, and Longs inject
        // nothing.
        s"""SELECT cycle, name, kind, true_value FROM sample WHERE run_id = ? AND cycle >= $first
           |AND (cycle - $first) % $every = 0 AND name IN (${names.map(_ => "?").mkString(", ")}) ORDER BY cycle""".stripMargin)) { p =>
        p.setLong(1, run)
        names.zipWithIndex.foreach((n, i) => p.setString(2 + i, n))
        Using.resource(p.executeQuery()) { rs =>
          Iterator.continually(rs.next()).takeWhile(identity)
            .map(_ => (rs.getLong(1), (rs.getString(2), rs.getString(3)), rs.getDouble(4)))
            .foldLeft(Option.empty[(Long, Map[(String, String), Double])]) {
              case (Some((cycle, values)), (at, key, v)) if at == cycle => Some((cycle, values + (key -> v)))
              case (pending, (at, key, v)) =>
                pending.foreach(flush)
                Some((at, Map(key -> v)))
            }.foreach(flush)
        }
      }
    Series(run, every, chosen, cycles.result(), columns.map(_.result()))

  private def count(table: String, run: Long) =
    sql(rows(s"SELECT COUNT(*) FROM $table WHERE run_id = ?")(_.setLong(1, run))(_.getLong(1)).headOption.getOrElse(0L))

  def sampleCount(run: Long): Either[StoreFailure, Long] = count("sample", run)

  def eventCount(run: Long): Either[StoreFailure, Long] = count("event", run)

  def close(): Unit = synchronized(Try(c.close()))
