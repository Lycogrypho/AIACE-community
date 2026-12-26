package it.grypho.scala.aiace
package app

import contract.*
import plantmodel.PlantModelRegistry
import simulation.{Scenario, ScenarioFailure, Simulation}

/** The scenarios shipped with AIACE (AIACE Q21), as classpath resources `scenario/<id>.json`, written for `uf-test` and
 *  its controllers - they name the CVs both kinds share. `checkDefinitions` holds this list to the files shipped, and
 *  loads each against `uf-test` with every kind (AIACE F_0111).
 */
object Scenarios:

  /** The shipped scenarios, by id, in the order the UI lists them. */
  val ids: Vector[String] = Vector("hybrid-drift", "manual-intervention", "nominal-day", "tuning-test", "valve-wear")

  /** A shipped scenario's text.
   *
   *  @param id the scenario
   */
  def text(id: String): Either[String, String] =
    plantmodel.Shipped.text("scenario", id, ids, "shipped scenario")

  /** What a scenario is checked against for a simulation: its plant model, its controller's CVs and schema.
   *
   *  @param sim the simulation
   */
  def context(sim: Simulation): Scenario.Context =
    Scenario.Context(sim.kind, sim.controller.toVector.flatMap(_.cvs), sim.controllerSchema)

  /** The contexts the shipped scenarios must load against: `uf-test` with each controller kind, by its id, or why one
   *  cannot be built (AIACE F_0111). */
  def shippedContexts: Either[String, Vector[(String, Scenario.Context)]] =
    PlantModelRegistry.installed.load("uf-test").left.map(_.mkString("; ")).flatMap { kind =>
      Controllers.kinds.toVector.sortBy(_._1).foldLeft(Right(Vector.empty): Either[String, Vector[(String, Scenario.Context)]]) {
        case (acc, (id, k)) =>
          acc.flatMap(cs => k.bind(kind.mvs, kind.pvs, ParameterValues.empty).left.map(f => s"$id: $f")
                              .map(ctl => cs :+ (id -> Scenario.Context(kind, ctl.cvs, k.parameters))))
      }
    }

  /** A shipped scenario, checked against a simulation.
   *
   *  @param id  the scenario
   *  @param sim the simulation it will drive
   *  @return the scenario, or every fault found
   */
  def load(id: String, sim: Simulation): Either[Vector[String], Scenario] =
    if !ids.contains(id) then Left(Vector(s"no shipped scenario '$id'"))
    else text(id).left.map(Vector(_)).flatMap { t =>
      Scenario.load(t, context(sim)).left.map { fs =>
        // Every shipped scenario is written for a controller: without one its setpoints name no CV (AIACE F_0067).
        val remedy = Option.when(sim.controller.isEmpty)(s"$id needs a controller, which this run does not have: bind one with Reset")
        remedy.toVector ++ fs.map(Scenario.describe)
      }
    }
