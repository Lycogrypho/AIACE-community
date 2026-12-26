package it.grypho.scala.aiace
package ui

import contract.*
import protocol.*

/** What each control of the page sends, checked against the descriptors before it is posted: the server
 *  checks again (AIACE Q24), but a value refused here is refused where the user typed it. Pure.
 */
object Commands:

  private def number(name: String, text: String): Either[String, Double] =
    text.trim.toDoubleOption.filter(_.isFinite).toRight(s"$name: '$text' is not a number")

  private def inRange(name: String, v: Double, r: ValueRange): Either[String, Double] =
    Either.cond(r.contains(v), v, s"$name: $v is outside ${Chart.render(r.lo)} .. ${Chart.render(r.hi)}")

  /** The operator's value of an MV.
   *
   *  @param run  the run's descriptors
   *  @param name the MV
   *  @param text what was typed
   */
  def manualMv(run: RunState, name: String, text: String): Either[String, ClientCommand] =
    for
      d <- run.mvs.find(_.name == name).toRight(s"no MV $name")
      v <- number(name, text).flatMap(inRange(name, _, d.range))
    yield ClientCommand.SetManualMv(name, v)

  /** An MV's station toggled (AIACE F_0032): into manual if it follows the controller, back to Auto if it is in manual.
   *
   *  @param run  the run's MVs in manual
   *  @param name the MV
   */
  def mvStation(run: RunState, name: String): ClientCommand =
    ClientCommand.SetMvStation(name, if run.manualMvs.contains(name) then Station.Auto else Station.Manual)

  /** A CV's setpoint or limit, or one limit of a band (AIACE F_0162).
   *
   *  @param run  the run's CVs
   *  @param name the reference: the CV, or `<cv>.lower` / `<cv>.upper` for a `within` CV
   *  @param text what was typed
   */
  def setpoint(run: RunState, name: String, text: String): Either[String, ClientCommand] =
    setpointValue(run, name, text).map(ClientCommand.SetSetpoint(name, _))

  private def setpointValue(run: RunState, name: String, text: String): Either[String, Double] =
    run.cvs.find(_.references.contains(name)).toRight(s"no CV reference $name")
      .flatMap(cv => number(name, text).flatMap(inRange(name, _, cv.range)))

  /** The setpoints and limits edited, applied together (AIACE F_0150): every field is checked, and every mistake said.
   *
   *  @param run   the run's CVs
   *  @param texts what was typed, by reference (a CV, or one limit of a band); empty fields are not edits
   */
  def setpoints(run: RunState, texts: Map[String, String]): Either[String, ClientCommand] =
    val edited  = run.cvs.flatMap(_.references).filter(n => texts.get(n).exists(_.trim.nonEmpty))
    val checked = edited.map(n => setpointValue(run, n, texts.getOrElse(n, "")).map(n -> _))
    val wrong = checked.collect { case Left(why) => why }
    if edited.isEmpty then Left("no setpoint edited")
    else if wrong.nonEmpty then Left(wrong.mkString("; "))
    else Right(ClientCommand.SetSetpoints(checked.collect { case Right(nv) => nv }.toMap))

  /** The noise levels, typed in % of range and sent as fractions (AIACE Q4), each at most 50 %.
   *
   *  @param measurement the measurement level, in %
   *  @param actuator    the actuator level, in %
   */
  def noise(measurement: String, actuator: String): Either[String, ClientCommand] =
    for
      m <- number("measurement noise", measurement).flatMap(inRange("measurement noise", _, ValueRange(0, 50)))
      a <- number("actuator noise", actuator).flatMap(inRange("actuator noise", _, ValueRange(0, 50)))
    yield ClientCommand.SetNoise(m / 100, a / 100)

  /** Run at a speed: cycles per second, or `max` for unthrottled.
   *
   *  @param speed what was typed
   */
  def run(speed: String): Either[String, ClientCommand] =
    if speed.trim.equalsIgnoreCase("max") then Right(ClientCommand.Run(SpeedSetting.Unthrottled))
    else number("speed", speed).filterOrElse(_ > 0, "speed: cycles per second, above 0, or max")
      .map(v => ClientCommand.Run(SpeedSetting.PerSecond(v)))

  /** A parameter, of the kind its specification says, inside its bounds.
   *
   *  @param schema the parameters
   *  @param target `plant` or `controller`
   *  @param name   the parameter
   *  @param text   what was typed
   */
  def parameter(schema: ParameterSchema, target: String, name: String, text: String): Either[String, ClientCommand] =
    for
      spec  <- schema.specs.find(_.name == name).toRight(s"no parameter $name")
      value <- spec.kind match
        case ParameterKind.Real(_, _) => number(name, text).map(ParameterValue.Real(_))
        case ParameterKind.Integer(_, _) =>
          text.trim.toLongOption.map(ParameterValue.Integer(_)).toRight(s"$name: '$text' is not a whole number")
        case ParameterKind.Flag =>
          text.trim.toBooleanOption.map(ParameterValue.Flag(_)).toRight(s"$name: true or false")
        case ParameterKind.Choice(_) => Right(ParameterValue.Choice(text.trim))
      _ <- spec.accept(value).left.map(_.toString)
    yield ClientCommand.SetParameter(target, name, value)

  /** A new run.
   *
   *  @param plantModel the plant model's id
   *  @param ts         the sample time typed, in seconds
   *  @param seed       the seed typed
   *  @param controller the controller kind chosen, or none
   */
  def reset(plantModel: String, ts: String, seed: String, controller: Option[String],
            keep: Set[Keep] = Set.empty): Either[String, ClientCommand] =
    for
      t <- number("Ts", ts).filterOrElse(_ > 0, "Ts: seconds, above 0")
      s <- seed.trim.toLongOption.toRight(s"seed: '$seed' is not a whole number")
    yield ClientCommand.Reset(plantModel, t, s, controller, keep)

  /** What marks a library scenario's choice under Play, apart from a shipped scenario's id (AIACE F_0153). */
  val LibraryPrefix = "library:"

  /** The choice under Play for a library scenario.
   *
   *  @param name its name
   */
  def libraryChoice(name: String): String = LibraryPrefix + name

  /** The library scenario a choice under Play names, if it names one.
   *
   *  @param choice the choice
   */
  def libraryName(choice: String): Option[String] =
    Option.when(choice.startsWith(LibraryPrefix))(choice.drop(LibraryPrefix.length)).filter(_.nonEmpty)

  /** Play the scenario chosen: a shipped one, or one of the library (AIACE F_0153); nothing when none is chosen.
   *
   *  @param choice the choice under Play
   */
  def play(choice: String): Option[ClientCommand] =
    libraryName(choice).map(ClientCommand.PlayLibraryScenario(_))
      .orElse(Option.when(choice.nonEmpty && !choice.startsWith(LibraryPrefix))(ClientCommand.PlayScenario(choice)))

  /** The reason in a refusal's body, `{"error": ...}`, or the body itself.
   *
   *  @param body the response
   */
  def reason(body: String): String =
    scala.util.Try(ujson.read(body)("error").str).getOrElse(body)
