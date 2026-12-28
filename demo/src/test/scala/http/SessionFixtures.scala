package it.grypho.scala.aiace
package http

import org.scalatest.Assertions.{assert, fail}
import protocol.{ClientCommand, RunState}

/** What the session's suites share (AIACE F_0202): a command that
 *  must be taken, the state read, and a session with a scenario library of its own.
 *
 *  Published in aiace-demo's tests JAR (classifier `tests`): its public signatures stay within a major version.
 */
object SessionFixtures:

  /** Applies a command the session must take. */
  def ok(s: Session, c: ClientCommand): Unit =
    val answer = s.command(c)
    assert(answer.isRight, s"$c: $answer")

  /** The session's state. */
  def state(s: Session): RunState = s.state.fold(e => fail(e), identity)
  /** A session on uf-test with a scenario library in a fresh temporary directory. */
  def withLibrary(test: (Session, app.ScenarioLibrary) => Unit): Unit =
    val dir = java.nio.file.Files.createTempDirectory("aiace-library")
    val lib = app.ScenarioLibrary(dir.resolve(app.ScenarioLibrary.Directory))
    val s   = Session.open("uf-test", library = Some(lib)).fold(e => fail(e), identity)
    try test(s, lib)
    finally
      s.close()
      lib.names.foreach(lib.delete)
      java.nio.file.Files.deleteIfExists(lib.dir)
      java.nio.file.Files.deleteIfExists(dir)

  /** A scenario that learns unless the controller has a model. */
  val learn = """{"format": 1, "name": "mine", "description": "d", "events": [{"at": 0, "mode": "Learn", "unless": "model"}]}"""
