package it.grypho.scala.aiace
package contract

import upickle.default.ReadWriter

/** What a controller does with its knowledge; the meaning is the same for every controller kind (AIACE Q8). */
enum Mode derives ReadWriter:
  /** Off (AIACE F_0163, the PLC's mode 0): the controller holds the applied MVs and neither learns nor adapts; its learned
   *  state is kept, and leaving Off starts from the applied MVs, as a controller just bound does. */
  case Off
  /** Acquire a model and a tuning. */
  case Learn
  /** Control with them, fixed. */
  case Control
  /** Control, and refine them. */
  case Hybrid

/** Who drives the MVs: the Auto / Manual station, orthogonal to [[Mode]] (AIACE Q12). */
enum Station derives ReadWriter:
  /** The controller's MVs are applied. */
  case Auto
  /** The operator's MVs are applied; the controller keeps stepping and tracks them. */
  case Manual

/** Who caused an event (AIACE Q22). */
enum EventSource derives ReadWriter:
  /** The user, from the UI. */
  case User
  /** A scenario's script. */
  case Scenario
  /** A controller: a fallback, a model update, a refusal. */
  case Controller
  /** The plant model: an alarm. */
  case PlantModel

/** Something that happened in a run, recorded in the database and shown in the UI.
 *
 *  @param source  who caused it
 *  @param kind    a short machine-readable name, e.g. `model-identified`: an [[EventType]]'s `wire`
 *  @param message one line for the user
 *  @param detail  structured data for the record, `ujson.Null` when there is none
 */
final case class Event(source: EventSource, kind: String, message: String, detail: ujson.Value) derives ReadWriter:
  /** Whether this event is of a kind: how a reactor compares, never with a literal (AIACE F_0142).
   *
   *  @param k the kind
   */
  def is(k: EventType): Boolean = kind == k.wire

/** Making events. */
object Event:
  /** An event of a known kind: the only way the server makes one, so a kind is never misspelt (AIACE F_0142).
   *
   *  @param source  who caused it
   *  @param kind    its kind
   *  @param message one line for the user
   *  @param detail  structured data, `ujson.Null` when there is none
   *  @return the event, its kind written as on the wire
   */
  def of(source: EventSource, kind: EventType, message: String, detail: ujson.Value = ujson.Null): Event =
    Event(source, kind.wire, message, detail)

/** A kind of event, one definition for who makes them and who reacts to them - the server's session, the page
 *  (AIACE F_0142): a kind compared as a string, misspelt, silently never matched. The wire form, the recorded runs and the
 *  exports keep the strings. The run's own and those every controller may emit are [[EventKind]]; a controller kind
 *  declares its own beside it, as its provider's `events` (AIACE F_0201).
 */
trait EventType:

  /** The kind as the stream, the database and the exports write it. */
  def wire: String

  /** Whether a controller's event of this kind puts a new model in force: the server records the model with it
   *  (AIACE F_0103). */
  def newModel: Boolean

/** The run's event kinds, and those every controller may emit (AIACE F_0142, AIACE F_0201).
 *
 *  @param wire     the kind as the stream, the database and the exports write it
 *  @param newModel whether a controller's event of this kind puts a new model in force
 */
enum EventKind(val wire: String, val newModel: Boolean = false) extends EventType:
  // The run, from commands (Simulation, Runner, Session).
  /** A command refused. */
  case Refused extends EventKind("refused")
  /** The plant model's phase entered. */
  case Phase extends EventKind("phase")
  /** Auto or Manual. */
  case Station extends EventKind("station")
  /** Off, Learn, Control or Hybrid. */
  case Mode extends EventKind("mode")
  /** The adaptation or excitation permission given or withheld (AIACE F_0163). */
  case Permission extends EventKind("permission")
  /** A setpoint set. */
  case Setpoint extends EventKind("setpoint")
  /** An operator's MV set. */
  case Mv extends EventKind("mv")
  /** The noise levels set. */
  case Noise extends EventKind("noise")
  /** A link offset set. */
  case Offset extends EventKind("offset")
  /** Parameters set. */
  case Parameter extends EventKind("parameter")
  /** A plant model's alarm raised. */
  case Alarm extends EventKind("alarm")
  /** A scenario started. */
  case Scenario extends EventKind("scenario")
  /** A scenario ended: at its stop, which pauses the run, or replaced by another (AIACE F_0145). */
  case ScenarioEnded extends EventKind("scenario-ended")
  /** A scenario's guarded event skipped: the controller has a model (AIACE F_0152). */
  case ScenarioSkipped extends EventKind("scenario-skipped")
  /** A scenario saved to the operator's library, or deleted from it (AIACE F_0153). */
  case ScenarioLibrary extends EventKind("scenario-library")
  /** The loop scored worse than its tuning promised, by more than the kind's margin (AIACE F_0180): autotuning starts by
   *  itself where adaptation is allowed, and is advised otherwise. */
  case PerformanceDegraded extends EventKind("performance-degraded")
  /** A run imported. */
  case Import extends EventKind("import")
  /** Recording's end, when it did not end cleanly. */
  case Recording extends EventKind("recording")
  // Autotuning (Session).
  /** A search started. */
  case AutotuneStarted extends EventKind("autotune-started")
  /** A search ended. */
  case AutotuneDone extends EventKind("autotune-done")
  /** A search refused or failed. */
  case AutotuneRefused extends EventKind("autotune-refused")
  /** A search stopped before its budget (AIACE F_0135). */
  case AutotuneStopped extends EventKind("autotune-stopped")
  // Learn and Hybrid (every learning controller).
  /** Learn's excitation paused at a learning limit. */
  case ExcitationPaused extends EventKind("excitation-paused")
  /** Learn's excitation resumed. */
  case ExcitationResumed extends EventKind("excitation-resumed")
  /** A model identified. */
  case ModelIdentified extends EventKind("model-identified", newModel = true)
  /** Identification refused. */
  case IdentificationRefused extends EventKind("identification-refused")
  /** The pairing check refused a model (the PID). */
  case PairingRefused extends EventKind("pairing-refused")
  /** A re-learning started. */
  case Relearning extends EventKind("relearning")
  /** A re-learning abandoned: Manual, or a CV unmeasured (AIACE F_0127). */
  case RelearningAbandoned extends EventKind("relearning-abandoned")
  /** A re-learnt model replaced the old. */
  case ModelSwapped extends EventKind("model-swapped", newModel = true)
  /** The old model kept after a re-learning. */
  case ModelKept extends EventKind("model-kept")
  // The PID (another kind's are its own, AIACE F_0201).
  /** The loops' tuning refused. */
  case TuningRefused extends EventKind("tuning-refused")
  /** A loop failed to step. */
  case LoopFailed extends EventKind("loop-failed")
  /** A setpoint loop's MV at a range limit. */
  case LoopSaturated extends EventKind("loop-saturated")
  /** An override took its MV. */
  case OverrideActive extends EventKind("override-active")
  /** An override gave its MV back. */
  case OverrideReleased extends EventKind("override-released")

/** Reading event kinds. */
object EventKind:
  /** The kind of a wire name, if it is one of these: a controller kind's own is not.
   *
   *  @param wire the name
   *  @return its kind
   */
  def of(wire: String): Option[EventKind] = values.find(_.wire == wire)

/** What a controller reports each cycle, for the UI (AIACE Q8, AIACE Q19).
 *
 *  @param phase   what it is doing: approaching, exciting, identifying, tuning, controlling, holding,
 *                 refusing - each kind may name its own
 *  @param quality the quality of what it learned, e.g. a prediction error as a fraction of range
 *  @param message why it refuses or what it waits for, empty when there is nothing to say
 *  @param ready   whether Control and Hybrid can run
 */
final case class ControllerStatus(phase: String, quality: Option[Double], message: String, ready: Boolean)
  derives ReadWriter

/** A plant-side phase of operation, moved through by the user (AIACE Q20, AIACE O37).
 *
 *  @param name             the phase, e.g. `Start`
 *  @param presets          MVs the phase sets on entry
 *  @param controllerActive `false` when the phase holds the station in Manual
 */
final case class PhaseDescriptor(name: String, presets: Values, controllerActive: Boolean) derives ReadWriter
