package it.grypho.scala.aiace
package controller
package configuration

import contract.*
import org.scalatest.Assertions.fail

/** What the configuration's suites share (AIACE F_0202: the open `ConfigurationSpec` and the kinds' own configuration
 *  specs): an entry on uf-test's names, a parameter set, and the readers of the verdicts.
 *
 *  Published in aiace-demo's tests JAR (classifier `tests`): its public signatures stay within a major version.
 */
object EntryFixtures:

  /** An entry of kind `kind` on uf-test's names, its parameters, CVs and extra members as given. */
  def entry(kind: String, parameters: String = "{}", cvs: String = """[{"alias": "FT2", "role": "setpoint", "unit": "m3/h", "terms": {"FT2": 1}},
      |{"alias": "dP", "role": "upper", "unit": "bar", "terms": {"PT1": 1, "PT2": -1}}]""".stripMargin, extra: String = "") =
    ujson.read(s"""{"name": "t", "kind": "$kind", "kindVersion": 1, "ts": 2, $extra
      |"inputs": [{"alias": "PT1", "role": "measured", "unit": "bar"}, {"alias": "PT2", "role": "measured", "unit": "bar"},
      |           {"alias": "FT2", "role": "measured", "unit": "m3/h"}],
      |"cvs": $cvs, "outputs": [{"alias": "P1", "unit": "%"}, {"alias": "FCV2", "unit": "%"}],
      |"parameters": $parameters}""".stripMargin)

  /** The parameter set the entries are read against. */
  val set = ParameterSet(Map("FT2" -> ValueRange(0, 2), "dP" -> ValueRange(0, 4)), Map("FT2" -> 0.5, "dP" -> 1.8),
                                 Map("dP" -> 1.5))

  /** An entry read, the test failed if it is refused. */
  def read(v: ujson.Value) = Entry.read("c", v).fold(fs => fail(fs.map(_.message).mkString("; ")), identity)
  /** The messages of a refusal, none if it was not refused. */
  def messages(r: Either[Vector[ConfigurationFailure], ?]) = r.left.getOrElse(Vector.empty).map(_.message)
