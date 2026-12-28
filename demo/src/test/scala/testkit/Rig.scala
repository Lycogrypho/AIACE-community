package it.grypho.scala.aiace
package testkit

import contract.*
import controller.identify.ArxModel
import controller.tune.{ScriptPoint, TuningScript}
import it.grypho.scala.leonardo.control.{ArxCriterion, arxOrderSelection}
import it.grypho.scala.leonardo.core.{Environment, _MatrixValue}
import it.grypho.scala.leonardo.probability.prbsSequence
import simulation.{Command, Cycle, Fixtures, Settings, Simulation}

/** `uf-test` as every kind's tests drive it (AIACE F_0202, the future `testkit`): the learning point, a simulation settled
 *  there, AIACE Q18's test case, and a model identified the way Learn identifies one (AIACE F_0027) - the plant model excited
 *  around the nominal Process point by a PRBS per MV, then `arxMimo` on the recorded pairs. Open: it names no kind,
 *  so the open and the pro suites share it. Tests may drive the real plant model; the import seam guards main code
 *  only (AIACE Q33).
 *
 *  Published in aiace-demo's tests JAR (classifier `tests`): its public signatures stay within a major version.
 */
object Rig:

  /** uf-test's CVs, as its controllers' file configures them for every kind. */
  val cvs: Vector[CvDescriptor] = app.Controllers.ufTestPid.cvs

  /** The nominal Process point of AIACE Q15, settled: P1 68.2 %, FCV1 66.7 %, FCV2 85 % (room for +-10 %). */
  val point: Values = Values.of("P1" -> 68.2, "FCV1" -> 66.7, "FCV2" -> 85.0)

  /** uf-test's pump-speed lag and transmitter dampings at their least, 0.05 s: within a 1 s cycle the plant model is
   *  then quasi-static, as a structural hypothesis of it may describe it: the pump acting at once and the PVs the true
   *  pressures and flows (AIACE F_0037, AIACE F_0214). Learn's ARX model refuses it:
   *  its CVs are then static functions of each other. */
  val quasiStatic: Map[String, Double] = Map("tau_p" -> 0.05, "tau_ft" -> 0.05, "tau_pt" -> 0.05)

  /** uf-test's pump-speed lag alone at its least: the quasi-static pump, and transmitters damped enough for Learn's
   *  ARX model beside a hypothesis's fit. */
  val pumpAtOnce: Map[String, Double] = Map("tau_p" -> 0.05)

  /** A simulation at the learning point, settled, fouling frozen so the model stays the one identified.
   *
   *  @param controller   the controller, if any
   *  @param plant        plant model parameters beside the frozen fouling, [[quasiStatic]] for instance
   *  @param schema       the controller's parameter schema
   *  @param controllerId the controller's kind id
   */
  def settled(controller: Option[Controller] = None, plant: Map[String, Double] = Map.empty,
              schema: ParameterSchema = ParameterSchema.empty, controllerId: Option[String] = None): Simulation =
    val kind   = Fixtures.kind
    val values = ParameterValues((plant + ("accel" -> 0.0)).map((n, v) => n -> ParameterValue.Real(v)))
    val model  = kind.instantiate(values).fold(f => throw IllegalStateException(f.toString), identity)
    val s0 = Simulation.start(kind, model, controller, Settings(), plantParameters = values, controllerSchema = schema,
                              controllerId = controllerId)
      .fold(f => throw IllegalStateException(f.toString), identity)
    val s1 = Fixtures.command(s0, Command.EnterPhase("Process"))
    val s2 = point.byName.foldLeft(s1)((s, nv) => Fixtures.command(s, Command.SetManualMv(nv._1, nv._2)))
    Fixtures.runCycles(s2, 120)._1

  /** AIACE Q18's test case. */
  val tuningTest: TuningScript = TuningScript(300,
    Vector(ScriptPoint(0, "FT2", 0.5), ScriptPoint(0, "FT1", 4.0), ScriptPoint(20, "FT2", 0.6), ScriptPoint(80, "FT1", 3.5),
           ScriptPoint(150, "FT2", 0.5)),
    Vector(ScriptPoint(220, "FT2", -0.05)))

  /** The CVs of a set of PVs, in the configuration's order. */
  def cvValues(pv: Values): Vector[Double] = cvs.map(_.value(pv).getOrElse(Double.NaN))

  /** The station switched to Auto. */
  def auto(s: Simulation): Simulation = Fixtures.command(s, Command.SetStation(Station.Auto))

  /** A CV's setpoint changed. */
  def sp(s: Simulation, name: String, v: Double): Simulation = Fixtures.command(s, Command.SetSetpoint(name, v))

  /** A CV's value at the last of some cycles, `NaN` without one. */
  def last(cs: Vector[Cycle], cv: String): Double =
    cs.lastOption.flatMap(c => cvs.find(_.name == cv).flatMap(_.value(c.pv))).getOrElse(Double.NaN)

  /** The fitted model: 600 cycles of PRBS, +-5 % of range per MV, each bit held 4 cycles; its orders chosen as Learn
   *  chooses them, by BIC over na 1 to 3 and nb 1 to 2 - an order the data cannot carry is skipped (AIACE F_0037: on
   *  this experiment na 2 or more is rank-deficient, and BIC's ARX(1, 3) holds the loop in a 0.3 % limit cycle the
   *  at-rest tests refuse, where ARX(1, 2) comes to rest). */
  lazy val model: ArxModel = fitted(1 to 3, 1 to 2)

  /** The model of the orders `na` x `nb` BIC prefers on the PRBS experiment of [[model]]. */
  def fitted(na: Range, nb: Range, noise: Double = 0.0): ArxModel =
    val n     = 600
    val mvs   = Vector("P1", "FCV1", "FCV2")
    val bits  = mvs.zipWithIndex.map((_, i) => prbsSequence(7, n / 4 + 1, 11L + i).fold(f => throw IllegalStateException(f.toString), identity))
    val start = Fixtures.command(settled(), Command.SetNoise(noise, 0.0))
    val (_, cycles) = (0 until n).foldLeft((start, Vector.empty[Cycle])) { case ((s, acc), k) =>
      val moved = mvs.zipWithIndex.foldLeft(s) { case (sim, (name, i)) =>
        Fixtures.command(sim, Command.SetManualMv(name, point.get(name).getOrElse(0.0) + 5.0 * bits(i)(k / 4)))
      }
      moved.step.fold(f => throw IllegalStateException(f.toString), (next, c) => (next, acc :+ c))
    }
    // u[k] is the MV applied in cycle k, y[k] the CV measured before it (cycle k-1's): then y[k+1] answers
    // u[k], nk = 1, the alignment the controller sees (StepInput: y(k) with applied = u(k-1)).
    val pairs = cycles.zip(cycles.drop(1))
    // Deviations from the series' means: an ARX model has no intercept, and on absolute values the inputs are
    // nearly constant columns (67-85 % +- 5), which Leonardo rightly refuses as unexcited (rank 11 of 12). The
    // increment-input realisation reads only increments and y(k), so the offsets cancel.
    def centred(rows: Vector[Vector[Double]]) =
      val mean = rows.transpose.map(c => c.sum / c.size)
      rows.map(_.zip(mean).map(_ - _))
    val u = centred(pairs.map((_, now) => mvs.map(now.applied.get(_).getOrElse(Double.NaN))))
    val y = centred(pairs.map((before, _) => cvValues(before.pv)))
    val env = Environment()
    val uMatrix = _MatrixValue(mvs.size, u.size, Array.tabulate(mvs.size * u.size)(i => u(i % u.size)(i / u.size)))
    val yMatrix = _MatrixValue(cvs.size, y.size, Array.tabulate(cvs.size * y.size)(i => y(i % y.size)(i / y.size)))
    arxOrderSelection(uMatrix, yMatrix, na, nb, 1 to 1, ArxCriterion.BIC, None, env).map(s => ArxModel(s.model, s.nk))
      .fold(f => throw IllegalStateException(f.toString), identity)
