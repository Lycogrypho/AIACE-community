package it.grypho.scala.aiace
package controller
package pid

import contract.*
import configuration.{ConfigurationFailure, EntryReader, FileFormat, KindProvider, KindRule, Matching, MinimumTs, Placeholders, Settings}

/** The PID kind as the configuration knows it (AIACE F_0201): its structure read from an entry - loops, overrides, valve
 *  positions, learning point -, its configuration parameters and their rules. */
final class PidProvider extends KindProvider("pid", 20):

  def label: String = "PID"

  private val limits = Vector(CvKind.UpperLimit, CvKind.LowerLimit, CvKind.Within).map(FileFormat.role)

  def build(r: EntryReader): (ControllerKind, Set[String], Vector[ConfigurationFailure]) =
    val (point, pointFailures) = r.numbers("learn_point_")
    val loops = r.names.map(n => n -> r.lenient(r.output(s"loop_$n")))
    val overs = r.names.map(n => n -> r.lenient(r.output(s"override_$n")))
    val positions = r.mvs.map(n => r.lenient(r.both(r.output(s"position_$n"), r.number(s"position_target_$n")).flatMap {
      case (Some(valve), Some(target)) => Right(Some(ValvePosition(n, valve, target)))
      case (None, None)                => Right(None)
      case (Some(_), None)             => Left(r.invalid(s"position_target_$n", PidConfig.noTarget(n)))
      case (None, Some(_))             => Left(r.invalid(s"position_target_$n", PidConfig.noPosition(n)))
    }))
    val config = PidConfig(r.mvs, r.cvs, r.set.setpoints, loops.flatMap((n, l) => l._1.map(PidLoop(n, _))),
                           overs.flatMap((n, o) => o._1.map(PidOverride(n, _))), positions.flatMap(_._1), point, r.set.learnLimits)
    val consumed = (r.names.flatMap(n => Vector(s"loop_$n", s"override_$n")) ++
      r.mvs.flatMap(n => Vector(s"position_$n", s"position_target_$n", s"learn_point_$n"))).toSet
    (PidKind(config), consumed,
     (loops ++ overs).flatMap(_._2._2) ++ positions.flatMap(_._2) ++ pointFailures ++ r.structure(config.problems))

  override def settings(mvs: Vector[String], cvs: Vector[CvDescriptor]): Vector[ParameterSpec] =
    cvs.filter(_.kind == CvKind.Setpoint).map(cv => Settings.output(s"loop_${cv.name}", ParameterScope.Cv(cv.name), mvs,
      s"the output whose loop holds ${cv.name} on its setpoint, in priority order of the CVs; without it, none")) ++
      cvs.filter(_.kind != CvKind.Setpoint).map(cv => Settings.output(s"override_${cv.name}", ParameterScope.Cv(cv.name), mvs,
        s"the output held back so that ${cv.name} stays within its limits; without it, none")) ++
      mvs.flatMap(n => Vector(
        Settings.output(s"position_$n", ParameterScope.Mv(n), mvs,
               s"the output $n brings back to position_target_$n, so the loop moving that output keeps room both ways; without it, none"),
        Settings.value(s"position_target_$n", n, s"where $n brings the output position_$n names, in that output's unit"),
        Settings.learnPoint(n)))

  override def rules: Vector[KindRule] = Vector(
    KindRule.CvRole("loop_<cv>", Vector(FileFormat.role(CvKind.Setpoint)), PidConfig.notSetpoint("<cv>")),
    KindRule.CvRole("override_<cv>", limits, PidConfig.notLimit("<cv>")),
    KindRule.Requires("position_<mv>", "position_target_<mv>", Matching.SameMember, PidConfig.noTarget("<mv>")),
    KindRule.Requires("position_target_<mv>", "position_<mv>", Matching.SameMember, PidConfig.noPosition("<mv>")),
    KindRule.Requires("position_<mv>", "loop_<cv>", Matching.ValueIsOutput, PidConfig.unmoved("<value>")))

  def placeholder: ControllerKind =
    PidKind(PidConfig(Vector("mv", "spare"), Vector(Placeholders.cv), Map.empty, Vector(PidLoop("cv", "mv")),
                      valvePositions = Vector(ValvePosition("spare", "mv", 50))))

  private val output = "one of the controller's outputs, by alias"

  override def derived: Map[String, String] =
    Map("loop_<cv>" -> output, "override_<cv>" -> output, "position_<mv>" -> s"$output, other than this one")

  override def minimumTs: Option[MinimumTs] = Some(MinimumTs(0.1))
