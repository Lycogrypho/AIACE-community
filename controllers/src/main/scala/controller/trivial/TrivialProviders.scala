package it.grypho.scala.aiace
package controller
package trivial

import contract.*
import configuration.{ConfigurationFailure, EntryReader, KindProvider}

/** The hold kind as the configuration knows it (AIACE F_0201): commissioning's (AIACE ACA-54, AIACE F_0176); it computes nothing, so it
 *  declares no least sample time. */
final class HoldProvider extends KindProvider("hold", 40):

  def label: String = "Hold"

  def build(r: EntryReader): (ControllerKind, Set[String], Vector[ConfigurationFailure]) = (HoldKind(r.mvs), Set.empty, Vector.empty)

  def placeholder: ControllerKind = HoldKind(Vector("mv"))

/** The follow kind as the configuration knows it (AIACE F_0201): commissioning's (AIACE ACA-54, AIACE F_0176), each output following one
 *  of the inputs. */
final class FollowProvider extends KindProvider("follow", 50):

  def label: String = "Follow"

  def build(r: EntryReader): (ControllerKind, Set[String], Vector[ConfigurationFailure]) =
    (FollowKind(FollowConfig(r.mvs, r.entry.inputs.map(_.alias))), Set.empty, Vector.empty)

  def placeholder: ControllerKind = FollowKind(FollowConfig(Vector("mv"), Vector("pv")))

  override def derived: Map[String, String] = Map("source_<mv>" -> "one of the controller's inputs, by alias; by default the first")
