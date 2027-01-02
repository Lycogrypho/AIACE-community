package it.grypho.scala.aiace
package controller
package identify

import contract.*
import it.grypho.scala.leonardo.control.ArxMimoModel
import it.grypho.scala.leonardo.core._MatrixValue

/** What one Learn cycle decided, whatever the kind (every kind's Learn is one experiment). */
enum LearnOutcome:
  /** Learn goes on.
   *
   *  @param next     Learn's next state
   *  @param proposal the MVs to propose
   *  @param events   what happened: a learning limit reached or cleared
   */
  case Going(next: Learning, proposal: Vector[Double], events: Vector[Event])
  /** The records are complete: the kind identifies on them.
   *
   *  @param next Learn's state, its records whole
   */
  case Complete(next: Learning)

/** Learn's experiment, whatever the kind: in Auto approach the learning point, excite it with a PRBS per MV
 *  under the learning limits; in Manual record the operator's moves. What is identified, and what the model becomes,
 *  is the kind's.
 */
object Learner:

  /** Learn at its start, in Auto (approaching) or in Manual (recording).
   *
   *  @param mvs      how many MVs
   *  @param settings the settings
   *  @param manual   whether the operator drives the MVs
   *  @return Learn's state, with its PRBS drawn
   */
  def start(mvs: Int, settings: LearnSettings, manual: Boolean): Learning =
    Learning(if manual then LearnPhase.Recording else LearnPhase.Approaching, 0, paused = false,
             Excitation.bits(mvs, settings), Vector.empty, "")

  /** Learn in the station it finds itself in this cycle, the operator being free to switch it on the way. To Auto while
   *  it recorded the operator's moves: the experiment starts from its approach. To Manual: it records the operator's
   *  moves, after the cycles already excited, which are as good as any.
   *
   *  @param l        Learn's state
   *  @param mvs      how many MVs
   *  @param settings the settings
   *  @param manual   whether the operator drives the MVs
   *  @return Learn's state for that station
   */
  def following(l: Learning, mvs: Int, settings: LearnSettings, manual: Boolean): Learning = l.phase match
    case LearnPhase.Recording if !manual  => start(mvs, settings, manual)
    case LearnPhase.Approaching if manual => start(mvs, settings, manual)
    case LearnPhase.Exciting if manual    => l.copy(phase = LearnPhase.Recording, k = 0, paused = false, message = "")
    case _                                => l

  /** Where an MV without a learning point is excited around: where it was when the excitation began, and before that
   *  where it is now - read again each cycle while excited, it ramped.
   *
   *  @param l Learn's state
   *  @param u the MVs applied
   *  @return the MVs that stand in for the missing learning points
   */
  def base(l: Learning, u: Vector[Double]): Vector[Double] = if l.k > 0 then l.records.headOption.fold(u)(_.u) else u

  /** One cycle of the experiment.
   *
   *  @param l        Learn's state
   *  @param settings the settings
   *  @param mvs      the MVs
   *  @param cvs      the CVs
   *  @param limits   each limit CV's learning limit, by name
   *  @param point    the learning point, per MV
   *  @param record   this cycle's record: the MVs applied, the CVs and PVs measured
   *  @param excitation whether the MVs may be excited: without it the approach holds the MVs and the
   *                    excitation pauses at the learning point, as at a learning limit; recording is passive and goes
   *                    on
   *  @return what to do
   */
  def advance(l: Learning, settings: LearnSettings, mvs: Vector[VariableDescriptor], cvs: Vector[CvDescriptor],
              limits: Map[String, Double], point: Vector[Double], record: Record, excitation: Boolean): LearnOutcome =
    def event(kind: EventKind, message: String) = Event.of(EventSource.Controller, kind, message)
    l.phase match
      case LearnPhase.Recording =>
        val next = l.copy(records = l.records :+ record)
        if next.records.size > settings.cycles then LearnOutcome.Complete(next) else LearnOutcome.Going(next, record.u, Vector.empty)
      case LearnPhase.Approaching if !excitation =>
        val said = Option.when(l.message != NotAllowed)(event(EventKind.ExcitationPaused, s"$NotAllowed: the MVs held")).toVector
        LearnOutcome.Going(l.copy(message = NotAllowed), record.u, said)
      case LearnPhase.Approaching =>
        val near = mvs.zip(record.u).zip(point).forall { case ((d, now), p) => math.abs(now - p) <= 0.005 * d.range.span }
        val said = Option.when(l.message == NotAllowed)(event(EventKind.ExcitationResumed, "excitation allowed: approaching the learning point")).toVector
        LearnOutcome.Going(if near then l.copy(phase = LearnPhase.Exciting, message = "") else l.copy(message = ""), point, said)
      case LearnPhase.Exciting =>
        val (over, clear) = LearningGuard.check(cvs, limits, record.y, settings.hysteresis)
        val paused = if over || !excitation then true else if l.paused && clear then false else l.paused
        val why    = if over then "a learning limit is reached" else NotAllowed
        val events =
          if paused && !l.paused then Vector(event(EventKind.ExcitationPaused, s"$why: back to the learning point"))
          else if !paused && l.paused then Vector(event(EventKind.ExcitationResumed, "below the learning limits again, and allowed"))
          else Vector.empty
        val proposal = if paused then point else Excitation.at(mvs, point, settings.amplitude, l.bits, l.k, settings.bit)
        val next = l.copy(k = if paused then l.k else l.k + 1, paused = paused, records = l.records :+ record,
                          message = if paused && !l.paused then why else if paused then l.message else "")
        if next.records.size > settings.cycles then LearnOutcome.Complete(next) else LearnOutcome.Going(next, proposal, events)
      case _ => LearnOutcome.Going(l, point, Vector.empty)

  /** Why an experiment waits while the PLC withholds `excitation.allowed`: one spelling for the status and
   *  the events. */
  val NotAllowed = "excitation is not allowed"

  /** The status message of a Learn state: what the page shows.
   *
   *  @param l        Learn's state
   *  @param settings the settings
   *  @return one line
   */
  def message(l: Learning, settings: LearnSettings): String = l.phase match
    case LearnPhase.Approaching => if l.message == NotAllowed then s"waiting: $NotAllowed" else "ramping to the learning point"
    case LearnPhase.Exciting    =>
      if l.paused then s"excitation paused: ${if l.message.nonEmpty then l.message else "a learning limit is reached"}"
      else s"exciting: cycle ${l.k} of ${settings.cycles}"
    case LearnPhase.Recording   => s"recording the operator's moves: ${l.records.size} of ${settings.cycles}"
    case _                      => l.message

/** An identified model's JSON form, every block row-major: a snapshot's and a recorded run's. */
object ArxJson:
  private def matrix(m: _MatrixValue): ujson.Value =
    ujson.Obj("rows" -> m.rows, "cols" -> m.cols, "data" -> ujson.Arr.from(m.toVector.map(ujson.Num(_))))
  private def readMatrix(v: ujson.Value): Option[_MatrixValue] =
    for
      r <- v.objOpt.flatMap(_.get("rows")).flatMap(_.numOpt).map(_.toInt)
      c <- v.objOpt.flatMap(_.get("cols")).flatMap(_.numOpt).map(_.toInt)
      d <- v.objOpt.flatMap(_.get("data")).flatMap(_.arrOpt).map(_.toVector.flatMap(_.numOpt))
      if r > 0 && c > 0 && d.size.toLong == r.toLong * c   // in Long: an Int product wraps round
    yield _MatrixValue(r, c, d.toArray)

  /** The model as JSON, as [[read]] reads it.
   *
   *  @param m the model
   *  @return the JSON
   */
  def write(m: ArxModel): ujson.Value =
    ujson.Obj("nk" -> m.nk, "a" -> ujson.Arr.from(m.arx.a.map(matrix)), "b" -> ujson.Arr.from(m.arx.b.map(matrix)))

  /** A model from JSON, if it is one.
   *
   *  @param v the JSON
   *  @return the model, none if the JSON is not one
   */
  def read(v: ujson.Value): Option[ArxModel] =
    def blocks(k: String) = v.objOpt.flatMap(_.get(k)).flatMap(_.arrOpt).map(_.toVector.map(readMatrix))
    for
      nk <- v.objOpt.flatMap(_.get("nk")).flatMap(_.numOpt).map(_.toInt)
      a  <- blocks("a") if a.forall(_.isDefined)
      b  <- blocks("b") if b.forall(_.isDefined) && b.nonEmpty
    yield ArxModel(ArxMimoModel(a.flatten, b.flatten), nk)

/** A model's step responses: what the PID's FOPDT per pair and its steady gains are read from. */
object StepResponse:

  /** The response of every CV to a unit step on one MV, applied from cycle 0, in deviations from rest: the model's
   *  predictor form `y[k] = sum A_i y[k-i] + sum B_l u[k-nk-l+1]`, so `y(0)` is 0 and the first answer comes at `nk`.
   *
   *  @param m      the model
   *  @param input  the MV stepped
   *  @param cycles the cycles simulated
   *  @return `y(0) .. y(cycles)`, one vector of CVs each
   */
  def of(m: ArxModel, input: Int, cycles: Int): Vector[Vector[Double]] =
    val p  = m.arx.a.headOption.orElse(m.arx.b.headOption).fold(0)(_.rows)
    val q  = m.arx.b.headOption.fold(0)(_.cols)
    val as = m.arx.a.map(x => (x.cols, x.toVector))
    val bs = m.arx.b.map(x => (x.cols, x.toVector))
    def times(mm: (Int, Vector[Double]), v: Vector[Double]): Vector[Double] =
      val (c, d) = mm
      Vector.tabulate(p)(i => (0 until c).foldLeft(0.0)((acc, j) => acc + d(i * c + j) * v(j)))
    def plus(a: Vector[Double], b: Vector[Double]) = a.zip(b).map(_ + _)
    val zeroY = Vector.fill(p)(0.0)
    val unit  = Vector.tabulate(q)(j => if j == input then 1.0 else 0.0)
    def u(k: Int) = if k >= 0 then unit else Vector.fill(q)(0.0)
    (0 until cycles).foldLeft(Vector(zeroY)) { (y, k) =>
      def back(j: Int) = if j >= 0 && j < y.size then y(j) else zeroY
      val auto = as.zipWithIndex.map((a, i) => times(a, back(k - i)))
      val ins  = bs.zipWithIndex.map((b, l) => times(b, u(k + 1 - m.nk - l)))
      y :+ (auto ++ ins).foldLeft(zeroY)(plus)
    }

  /** The steady gains, CVs from MVs, read off the step responses' ends - if every response has settled: over its
   *  last tenth it moves by at most 1 % of its end value (or by 1e-9, a response of zero).
   *
   *  @param m      the model
   *  @param cycles the cycles each response runs
   *  @return `gain(i)(j)`, CV i from MV j, or none when a response has not settled
   */
  def gains(m: ArxModel, cycles: Int): Option[Vector[Vector[Double]]] =
    val q         = m.arx.b.headOption.fold(0)(_.cols)
    val responses = (0 until q).toVector.map(j => of(m, j, cycles))
    val settled = responses.forall { r =>
      val tail = r.takeRight(math.max(2, cycles / 10))
      r.last.indices.forall { i =>
        val values = tail.map(_(i))
        values.forall(_.isFinite) && values.max - values.min <= math.max(1e-9, 0.01 * math.abs(r.last(i)))
      }
    }
    Option.when(settled)(responses.map(_.last).transpose)
