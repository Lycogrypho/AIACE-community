package it.grypho.scala.aiace
package ui

import com.raquo.laminar.api.L.*
import contract.*
import org.scalajs.dom
import protocol.*
import upickle.default.{read, write}

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSGlobal
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

/** Plotly, which the page loads from the vendored file; the calls the client makes. */
@js.native
@JSGlobal("Plotly")
private object Plotly extends js.Object:
  def react(root: dom.Element, data: js.Any, layout: js.Any, config: js.Any): js.Any = js.native
  val Plots: Plots = js.native

/** Plotly's functions on a drawn plot. */
@js.native
private trait Plots extends js.Object:
  /** Redraws a plot to its box's size; fails for an element without a displayed plot. */
  def resize(root: dom.Element): js.Any = js.native

/** How the page reaches the server: `fetch` in the browser, a stub in the render tests, which run
 *  in jsdom with no server. Each call answers the status and the body.
 */
private[ui] trait Http:
  def get(url: String): Future[(Int, String)]
  def post(url: String, body: String): Future[(Int, String)]

/** The browser's `fetch`. */
private[ui] object FetchHttp extends Http:
  private def future[A](p: js.Thenable[A]): Future[A] = js.Thenable.Implicits.thenable2future(p)
  private def answer(r: dom.Response) = future(r.text()).map(body => (r.status, body))
  def get(url: String): Future[(Int, String)] = future(dom.fetch(url)).flatMap(answer)
  def post(url: String, body: String): Future[(Int, String)] =
    future(dom.fetch(url, js.Dynamic.literal(method = "POST", body = body).asInstanceOf[dom.RequestInit])).flatMap(answer)

/** The page: a top bar for the run, the plant panel with its P&ID, the chart, the
 *  controller panel, and the Parameters... drawer. A thin rendering of [[PageState]]: every value shown
 *  comes from the server's state or stream, every action is a [[protocol.ClientCommand]] built by
 *  [[Commands]].
 */
object Page:

  private val state  = Var(PageState.empty)
  private val signal = state.signal

  private val speedText = Var("10")
  private val tsText    = Var("1")
  private val seedText  = Var("0")
  private val noiseM    = Var("0")
  private val noiseA    = Var("0")
  // The controller chosen for the next Reset, none until the user picks one: the bound one stands for it.
  private val chosen    = Var(Option.empty[String])
  // The plant model chosen for the next Reset, none until the user picks one: the run's stands for it.
  private val chosenModel = Var(Option.empty[String])
  private val scenario  = Var("")
  private val saving    = Var(false)

  private def future[A](p: js.Thenable[A]): Future[A] = js.Thenable.Implicits.thenable2future(p)

  /** How the page reaches the server; the render tests replace it. */
  private[ui] var http: Http = FetchHttp

  /** The page's state, as the render tests read it. */
  private[ui] def current: PageState = state.now()

  /** Back to the first state, for the render tests: the page is one object. */
  private[ui] def reset(): Unit =
    state.set(PageState.empty)
    edits.set(Map.empty)
    resetting.set(false)
    saving.set(false)
    keeping.set(Keep.values.toSet)
    recorded.set(Vector.empty)
    comparing.set(("", ""))
    picked.set(Set.empty)
    compared.set(None)
    chosen.set(None)
    chosenModel.set(None)

  private def run: Option[RunState] = state.now().run

  /** The bound controller's id, "" for none. */
  private def bound(s: PageState): String = s.run.flatMap(_.controller).getOrElse("")

  /** The controller the next Reset binds, "" for none: the one chosen, else the bound one. */
  private val choice: Signal[String] = chosen.signal.combineWith(signal).map((c, s) => c.getOrElse(bound(s)))

  /** The plant model the next Reset runs, "" before the first run: the one chosen, else the run's. */
  private val modelChoice: Signal[String] =
    chosenModel.signal.combineWith(signal).map((c, s) => c.getOrElse(s.run.fold("")(_.plantModel)))

  /** Whether the run has no controller: its modes and station mean nothing then. */
  private val unbound = signal.map(_.run.flatMap(_.controller).isEmpty)

  /** Fetches `/api/state` into the page. */
  private[ui] def refresh(): Future[Unit] =
    http.get("/api/state").map { (_, body) =>
      Try(read[RunState](body)).foreach(r => state.update(_.withRun(r)))
    }.recover { case NonFatal(e) => unanswered(Area.Run, e) }

  /** Shows, in the area that asked, that the server did not answer a request (it was dropped). */
  private def unanswered(area: Area, e: Throwable): Unit =
    state.update(_.copy(error = Some(Notice(area, s"the server did not answer: ${e.getMessage}"))))

  /** A request's answer handled, or its failure shown in `area`.
   *
   *  @param area    where a failure is shown
   *  @param request the request
   *  @param handle  what to do with the status and body
   */
  private def answered(area: Area, request: Future[(Int, String)])(handle: (Int, String) => Unit): Unit =
    request.onComplete {
      case Success((status, body)) => handle(status, body)
      case Failure(e)              => unanswered(area, e)
    }

  /** Whether the event stream reaches the server: the browser retries a lost one by itself.
   *
   *  @param open whether it does
   */
  private[ui] def connected(open: Boolean): Unit = state.update(_.copy(offline = !open))

  /** Folds a stream message into the page, as `/api/stream` does. */
  private[ui] def receive(m: StreamMessage): Unit = state.update(_.fold(m))

  /** Posts a command, or shows why it was refused - here or by the server - in the area that sent it. */
  private def send(command: Either[String, ClientCommand], area: Area = Area.Run, done: () => Unit = () => ()): Unit = command match
    case Left(reason) => state.update(_.copy(error = Some(Notice(area, reason))))
    case Right(c) =>
      answered(area, http.post("/api/command", write(c))) { (status, body) =>
        if status == 200 then
          state.update(_.copy(error = None))
          done()
          refresh()
        else state.update(_.copy(error = Some(Notice(area, Commands.reason(body)))))
      }

  /** The last refusal, if it belongs to `area`. */
  private def notice(area: Area): HtmlElement =
    div(cls := "error", child.text <-- signal.map(_.error.filter(_.area == area).fold("")(_.text)))

  /** Posts a chosen export document to `/api/import`, and shows the server's verdict. */
  private def importFile(chooser: dom.html.Input): Unit =
    Option(chooser.files).filter(_.length > 0).map(_(0)).foreach { file =>
      answered(Area.Run, future(file.text()).flatMap(text => http.post("/api/import", text))) { (status, body) =>
        if status == 200 then
          state.update(_.copy(error = None))
          refresh()
        else state.update(_.copy(error = Some(Notice(Area.Run, s"import refused: ${Commands.reason(body)}"))))
      }
    }

  /** Posts a scenario the operator wrote to `/api/scenario`, which checks it against the run and plays it,
   *  and saves it into the library under its file's name when "save to library" is ticked. */
  private def uploadScenario(chooser: dom.html.Input): Unit =
    Option(chooser.files).filter(_.length > 0).map(_(0)).foreach { file =>
      val url = if saving.now() then s"/api/scenario?save=${js.URIUtils.encodeURIComponent(file.name)}" else "/api/scenario"
      answered(Area.Run, future(file.text()).flatMap(text => http.post(url, text))) { (status, body) =>
        if status == 200 then
          state.update(_.copy(error = None))
          refresh()
        else state.update(_.copy(error = Some(Notice(Area.Run, s"scenario refused: ${Commands.reason(body)}"))))
      }
      chooser.value = ""
    }

  /** Stream messages received since the last tick of the clock. */
  private val inbox = Var(Vector.empty[StreamMessage])

  /** Follows `/api/stream`: messages wait in the inbox for the clock. */
  private def listen(): Unit =
    val source = dom.EventSource("/api/stream")
    source.onopen = (_: dom.Event) => connected(true)
    source.onerror = (_: dom.Event) => connected(false)
    source.onmessage = (e: dom.MessageEvent) =>
      Try(read[StreamMessage](e.data.toString)).foreach(m => inbox.update(_ :+ m))

  /** The page's clock: the stream is folded in and the chart redrawn at most this often, not on every
   *  message - at the stream's 10 Hz, panels and chart kept a browser a third to a half of a core busy. */
  private val TickMillis = 250.0

  /** One tick: the messages received since the last one folded in together - folding is sequential, so the state
   *  is the one message-by-message folding gives - then the chart redrawn if it changed. */
  private def tick(): Unit =
    val messages = inbox.now()
    if messages.nonEmpty then
      inbox.set(Vector.empty)
      state.update(s => messages.foldLeft(s)(_.fold(_)))
      if messages.exists(_.events.nonEmpty) then refresh()
    redraw()

  /** The state the chart shows. */
  private val drawn = Var(Option.empty[PageState])

  /** Redraws while the page is visible and the chart's state changed. */
  private def redraw(): Unit =
    val s = state.now()
    if !dom.document.hidden && drawn.now().forall(Chart.changed(_, s)) && draw(s) then drawn.set(Some(s))

  /** Draws `s`, if there is a chart to draw it in and a run to draw. */
  private def draw(s: PageState): Boolean =
    (for
      root   <- Option(dom.document.getElementById("chart"))
      figure <- Chart.figure(s)
    yield
      val data   = figure.traces.map(Chart.plotly(_, figure.view)).toJSArray
      val config = js.Dynamic.literal(responsive = true, displaylogo = false)
      Plotly.react(root, data, js.JSON.parse(figure.layout.render()), config)
      true
    ).getOrElse(false)

  /** Redraws the chart whenever its box changes size. Plotly's `responsive` follows the window alone, but the box also
   *  shrinks when the events or a refusal under it, or a second line of the top bar, take room: the chart then covered
   *  the first events. Where the browser has no observer, the chart follows the window only.
   *
   *  @param box the chart's element
   */
  private def fit(box: dom.Element): Unit =
    if js.typeOf(js.Dynamic.global.ResizeObserver) != "undefined" then
      dom.ResizeObserver((_, _) => if box.classList.contains("js-plotly-plot") then Plotly.Plots.resize(box)).observe(box)

  private def latest(s: PageState, f: CycleSample => Values, name: String): String =
    s.window.lastOption.flatMap(c => f(c).get(name)).fold("-")(Chart.render)

  private def onOff(on: Boolean) = if on then "on" else ""

  private def status(s: PageState): String =
    val cycle = s.window.lastOption.fold(s.run.fold("-")(_.cycle.toString))(c => s"${c.cycle} (t = ${Chart.render(c.time)} s)")
    val run   = if s.running then "running" else "paused"
    val over  = s.run.fold("")(r => if r.overruns > 0 then s" - ${r.overruns} overrun(s)" else "")
    val skip  = if s.skipped > 0 then s" - ${s.skipped} cycle(s) not drawn" else ""
    s"cycle $cycle - $run$over$skip" + s.failure.fold("")(f => s" - stopped: $f")

  private def field(v: Var[String], width: String = "short") =
    input(cls := width, typ := "text", value := v.now(), onInput.mapToValue --> v.writer)

  private def topBar: HtmlElement =
    div(cls := "topbar",
      span(cls := "brand", s"${Aiace.name}"),
      child.maybe <-- signal.map(s => Option.when(s.offline)(span(cls := "offline", "connection to the server lost - retrying"))),
      button("Run", onClick --> (_ => send(Commands.run(speedText.now())))), field(speedText), span("cycles/s or max"),
      button("Pause", onClick --> (_ => send(Right(ClientCommand.Pause)))),
      button("Step", onClick --> (_ => send(Right(ClientCommand.Step)))),
      span(cls := "gap"),
      span("Ts"), field(tsText), span("seed"), field(seedText),
      // The plant models the server offers, when it offers more than one; rebuilt only when the list changes.
      child.maybe <-- signal.map(_.run.toVector.flatMap(_.plantModels)).distinct.map(ms => Option.when(ms.size > 1)(
        select(cls := "plant-models", onChange.mapToValue --> (v => chosenModel.set(Some(v))),
          ms.map(m => option(value := m, m, selected <-- modelChoice.map(_ == m)))))),
      // The kinds the server offers, in their order; rebuilt only when the list changes, as the scenarios.
      select(onChange.mapToValue --> (v => chosen.set(Some(v))),
        children <-- signal.map(_.run.toVector.flatMap(_.controllerKinds)).distinct.map(_.map(k =>
          option(value := k.id, k.label, selected <-- choice.map(_ == k.id)))),
        option(value := "", "no controller", selected <-- choice.map(_.isEmpty))),
      // The choice applies only at Reset, which restarts the run: say so while it differs from the bound one,
      // or the plant model chosen from the run's.
      child.maybe <-- choice.combineWith(modelChoice, signal).map { (c, m, s) =>
        Option.when(s.run.exists(r => r.controller.getOrElse("") != c || r.plantModel != m))(span(cls := "pending", "press Reset to apply"))
      },
      button("Reset...", title := "a new run: asks what to keep of this one", onClick --> (_ => resetting.set(true))),
      span(cls := "gap"),
      // The options are rebuilt only when the list changes: rebuilt with every stream message, they dropped the
      // choice back to "scenario..." ten times a second. The selected one follows the choice.
      // The library's scenarios follow the shipped ones; one that no longer fits the run is greyed, its reason
      // in its tooltip.
      select(onChange.mapToValue --> scenario.writer, option(value := "", "scenario..."),
        children <-- signal.map(_.run.toVector.flatMap(_.scenarios)).distinct.map(_.map(id =>
          option(value := id, id, selected <-- scenario.signal.map(_ == id)))),
        children <-- signal.map(_.run.toVector.flatMap(_.library)).distinct.map(_.map { l =>
          val choice = Commands.libraryChoice(l.name)
          option(value := choice, s"${l.name} (library)", disabled := l.refused.isDefined, title := l.refused.getOrElse(""),
            selected <-- scenario.signal.map(_ == choice))
        })),
      button("Play", onClick --> (_ => Commands.play(scenario.now()).foreach(c => send(Right(c))))),
      child.maybe <-- scenario.signal.map(c => Commands.libraryName(c).map(name =>
        button("Delete", title := "delete this scenario from the library", onClick --> { _ =>
          if dom.window.confirm(s"Delete the scenario '$name' from the library?") then
            send(Right(ClientCommand.DeleteLibraryScenario(name)))
            scenario.set("")
        }))),
      label(cls := "import", "Load scenario...",
        input(typ := "file", accept := ".json", display := "none", inContext(el => onChange --> (_ => uploadScenario(el.ref))))),
      label(title := "save a loaded scenario into the library, under its file's name",
        input(typ := "checkbox", checked <-- saving.signal, onChange.mapToChecked --> saving.writer), " save to library"),
      child.maybe <-- signal.map(_.scenarioPlaying.map(p => span(cls := "playing", p))),
      span(cls := "gap"),
      span("noise % meas."), field(noiseM), span("act."), field(noiseA),
      button("Set noise", onClick --> (_ => send(Commands.noise(noiseM.now(), noiseA.now())))),
      span(cls := "gap"),
      button(child.text <-- signal.map(s => if s.run.exists(_.recording) then "Stop recording" else "Record"),
        cls <-- signal.map(s => onOff(s.run.exists(_.recording))),
        disabled <-- signal.map(_.run.forall(_.database.isEmpty)),
        onClick --> (_ => send(Right(ClientCommand.SetRecording(!run.exists(_.recording)))))),
      child.maybe <-- signal.map(_.run.flatMap(_.recordedRun).map(id => a(href := s"/api/csv?run=$id", s"CSV of run $id"))),
      span(cls := "gap"),
      a(href := "/api/export", "Export"),
      label(cls := "import", "Import",
        input(typ := "file", accept := ".json", display := "none", inContext(el => onChange --> (_ => importFile(el.ref))))),
      span(cls := "status", child.text <-- signal.map(status)),
      child.maybe <-- signal.map(s => Option.when(s.raisedAlarms.nonEmpty)(
        span(cls := "alarm", s"ALARM: ${s.raisedAlarms.mkString(", ")}"))))

  private def mvRow(d: VariableDescriptor): HtmlElement =
    div(cls := "row",
      span(cls := "name", d.name),
      span(cls := "value", child.text <-- signal.map(s => s"${latest(s, _.applied, d.name)} ${d.unit}")),
      input(cls := "short", typ := "text", placeholder := "manual",
        disabled <-- signal.map(_.run.exists(r => !r.operates(d.name))),
        onChange.mapToValue --> (v => run.foreach(r => send(Commands.manualMv(r, d.name, v), Area.Plant)))),
      // The MV's own station: in manual it takes the operator's value while the others follow the controller.
      button("M", cls <-- signal.map(s => onOff(s.run.exists(_.manualMvs.contains(d.name)))),
        title := s"${d.name} in manual: the operator's value, in Auto too",
        onClick --> (_ => run.foreach(r => send(Right(Commands.mvStation(r, d.name)), Area.Plant)))))

  private def pvRow(d: VariableDescriptor): HtmlElement =
    div(cls := "row",
      span(cls := "name", d.name),
      span(cls := "value", child.text <-- signal.map(s => s"${latest(s, _.transmitted, d.name)} ${d.unit}")),
      span(cls := "faint", child.text <-- signal.map(s => s"true ${latest(s, _.pv, d.name)}")))

  private def plantPanel: HtmlElement =
    div(cls := "panel",
      h2(child.text <-- signal.map(_.run.fold("Plant model")(_.plantModelName))),
      div(cls := "row", children <-- signal.map(_.run.toVector.flatMap(_.phases)).split(_.name) { (name, _, _) =>
        button(name, cls <-- signal.map(s => onOff(s.run.flatMap(_.phase).contains(name))),
          onClick --> (_ => send(Right(ClientCommand.EnterPhase(name)), Area.Plant)))
      }),
      notice(Area.Plant),
      h3("Manipulated variables"),
      div(children <-- signal.map(_.run.toVector.flatMap(_.mvs)).split(_.name)((_, d, _) => mvRow(d))),
      h3("Process variables"),
      div(children <-- signal.map(_.run.toVector.flatMap(_.pvs)).split(_.name)((_, d, _) => pvRow(d))),
      diagram)

  /** The plant model's P&ID: an SVG drawing inlined and filled from every cycle, any other picture shown as
   *  it is; nothing before the first state or for a plant model without a diagram.
   */
  private def diagram: HtmlElement =
    div(child.maybe <-- signal.map(_.run.flatMap(_.diagram)).distinct.map(_.map(drawing)))

  private def drawing(name: String): HtmlElement =
    if Diagram.live(Some(name)) then
      val bound = Var(Option.empty[Diagram.Binding])
      div(cls := "pid live", onMountCallback(ctx => load(ctx.thisNode.ref, bound)),
        signal.combineWith(bound.signal) --> ((s, b) => b.foreach(Diagram.fill(_, s))))
    else img(cls := "pid", src := "/api/diagram", alt := "P&ID")

  /** Fetches the SVG drawing into `box`, sanitised, binds it once and fills it from the page's state. */
  private def load(box: dom.Element, bound: Var[Option[Diagram.Binding]]): Unit =
    def failed(why: String): Unit = state.update(_.copy(error = Some(Notice(Area.Plant, s"the P&ID could not be loaded: $why"))))
    answered(Area.Plant, http.get("/api/diagram")) { (status, body) =>
      if status == 200 then
        Diagram.sanitized(body) match
          case Right(svg) =>
            box.textContent = ""
            box.appendChild(svg): Unit
            bound.set(Some(Diagram.bind(box)))
          case Left(why) => failed(why)
      else failed(Commands.reason(body))
    }

  /** The setpoints typed and not yet applied, by CV. */
  private val edits = Var(Map.empty[String, String])

  /** Sends every edited setpoint as one command, and clears the fields once the server took it. */
  private def applySetpoints(): Unit =
    run.foreach(r => send(Commands.setpoints(r, edits.now()), Area.Controller, () => edits.set(Map.empty)))

  /** A CV beside its setpoint: its value, the setpoint in force, the error or the margin to its limit -
   *  flagged when passed - and the field to edit it; a `within` CV shows its band and has a field per limit. */
  private def setpointRow(cv: CvDescriptor): HtmlElement =
    val reading = signal.map(_.reading(cv.name))
    val band    = cv.kind == CvKind.Within
    def field(ref: String) =
      input(typ := "text", placeholder := (if band then ref.stripPrefix(s"${cv.name}.") else "new"),
        cls <-- edits.signal.map(e => if e.get(ref).exists(_.trim.nonEmpty) then "short edited" else "short"),
        controlled(value <-- edits.signal.map(_.getOrElse(ref, "")), onInput.mapToValue --> (v => edits.update(_.updated(ref, v)))),
        onKeyDown.filter(_.key == "Enter") --> (_ => applySetpoints()))
    div(Seq[Modifier[HtmlElement]](cls := "row", span(cls := "name", cv.name),
      span(cls := "value", child.text <-- reading.map(r => s"${r.value.fold("-")(Chart.render)} ${cv.unit}")),
      span(cls := "faint", child.text <-- signal.map(s =>
        s"${if band then "band" else "SP"} ${cv.references.map(latest(s, _.sp, _)).mkString(" .. ")}")),
      span(cls <-- reading.map(r => if r.violated then "violated" else "faint"),
        child.text <-- reading.map(r => s"${if r.limit then "margin" else "error"} ${r.error.fold("-")(Chart.render)}"))) ++
      cv.references.map(field)*)

  private def controllerPanel: HtmlElement =
    div(cls := "panel",
      h2("Controller"),
      p(child.text <-- signal.map(_.run.flatMap(_.controller).fold(
        "No controller bound: choose a controller beside Reset and press Reset... - it restarts the run.")(id => s"Controller: $id"))),
      div(cls := "row", Mode.values.toSeq.map(m =>
        button(m.toString, cls <-- signal.map(s => onOff(s.run.exists(r => r.controller.isDefined && r.mode == m))),
          disabled <-- unbound, onClick --> (_ => send(Right(ClientCommand.SetMode(m)), Area.Controller))))),
      div(cls := "row", Station.values.toSeq.map(st =>
        button(st.toString, cls <-- signal.map(s => onOff(s.run.exists(_.station == st))),
          disabled <-- unbound, onClick --> (_ => send(Right(ClientCommand.SetStation(st)), Area.Controller))))),
      // The PLC's two permissions: what the controller may do by itself, and whether it may excite the MVs.
      div(cls := "row",
        button("Adaptation", cls <-- signal.map(s => onOff(s.run.exists(_.adaptation))), disabled <-- unbound,
          title := "allowed: Hybrid may update the model by itself; withheld: it controls as Control does",
          onClick --> (_ => run.foreach(r => send(Right(ClientCommand.SetAdaptation(!r.adaptation)), Area.Controller)))),
        button("Excitation", cls <-- signal.map(s => onOff(s.run.exists(_.excitation))), disabled <-- unbound,
          title := "allowed: Learn and re-learning may excite the MVs; withheld: they wait",
          onClick --> (_ => run.foreach(r => send(Right(ClientCommand.SetExcitation(!r.excitation)), Area.Controller))))),
      // Autotune needs a model; why it is greyed out is on the button.
      div(cls := "row",
        button("Autotune",
          disabled <-- signal.map(s => s.run.flatMap(_.controller).isEmpty || s.modelReady.contains(false)),
          title <-- signal.map { s =>
            if s.run.flatMap(_.controller).isEmpty then "no controller bound: choose a controller beside Reset and press Reset"
            else if s.modelReady.contains(false) then "no model yet: Learn one first"
            else "tune the controller on its identified model, in the background"
          },
          onClick --> (_ => send(Right(ClientCommand.Autotune), Area.Controller))),
        // A search may run for hours: Stop keeps the tuning in force.
        button("Stop", disabled <-- signal.map(!_.autotuning.exists(_.startsWith("running"))),
          title := "stop the autotuning under way; the tuning in force is kept",
          onClick --> (_ => send(Right(ClientCommand.StopAutotune), Area.Controller))),
        span(cls := "faint", "on the identified model, in the background")),
      p(cls := "faint", child.text <-- signal.map(_.autotuning.fold("")(a => s"Autotuning: $a"))),
      notice(Area.Controller),
      h3("Setpoints"),
      div(children <-- signal.map(_.run.toVector.flatMap(_.cvs)).split(_.name)((_, cv, _) => setpointRow(cv))),
      // The edits apply together, on one cycle: an operator changing FT2 and FT1 for one production change.
      div(cls := "row",
        button("Apply", disabled <-- edits.signal.map(_.values.forall(_.trim.isEmpty)),
          title := "apply every setpoint edited, together; Enter in a field does the same", onClick --> (_ => applySetpoints())),
        span(cls := "faint", "edited fields are marked until applied")),
      h3("Status"),
      p(child.text <-- signal.map(_.window.lastOption.flatMap(_.status).fold("-") { st =>
        s"${st.phase}${st.quality.fold("")(q => s", quality ${Chart.render(q)}")}${if st.message.isEmpty then "" else s" - ${st.message}"}"
      })))

  private def shown(v: Option[ParameterValue]): String = v.fold("-") {
    case ParameterValue.Real(x)    => Chart.render(x)
    case ParameterValue.Integer(n) => n.toString
    case ParameterValue.Flag(b)    => b.toString
    case ParameterValue.Choice(c)  => c
  }

  /** One parameter on the grid of the drawer: name, value, field and unit aligned in columns, the
   *  description last and as the name's tooltip - between them, its varying length pushed the values out of line. A
   *  choice is picked from its options, not typed (the priority's orders). */
  private def parameterRow(spec: ParameterSpec, current: Signal[Option[ParameterValue]], set: String => Unit): HtmlElement =
    val field = spec.kind match
      case ParameterKind.Choice(options) =>
        select(cls := "short", onChange.mapToValue --> set,
          options.map(o => option(value := o, o, selected <-- current.map(_.contains(ParameterValue.Choice(o))))))
      case _ => input(cls := "short", typ := "text", onChange.mapToValue --> set)
    div(cls := "param",
      span(cls := "name", title := spec.description, spec.name),
      span(cls := "value", title <-- current.map(shown), child.text <-- current.map(shown)),
      field,
      span(cls := "unit", spec.unit),
      span(cls := "description", spec.description))

  /** Whether the Reset dialog is open. */
  private val resetting = Var(false)

  /** What Reset keeps of the run it replaces: all of it until unticked, remembered between Resets. */
  private val keeping = Var(Keep.values.toSet)

  private def keepLabel(k: Keep): String = k match
    case Keep.Setpoints            => "setpoints"
    case Keep.ManualMvs            => "operator MVs"
    case Keep.ControllerParameters => "controller parameters (same controller only)"
    case Keep.PlantParameters      => "plant model parameters"
    case Keep.Model                => "identified model (same controller and Ts)"

  /** Reset's dialog: export the run first if wanted, choose what the new run keeps, then Reset or Cancel. */
  private def resetDialog: HtmlElement =
    div(cls := "dialog", display <-- resetting.signal.map(if _ then "" else "none"),
      h3("Reset"),
      p("A new run from cycle 0, paused, with Ts, seed and the controller chosen in the top bar."),
      p(a(href := "/api/export", "Export the current run first"), " - the whole run as a file, to Import later."),
      p("Keep from this run - each value is checked against the new run, and refused there if it no longer fits:"),
      Keep.values.toSeq.map(k =>
        div(label(input(typ := "checkbox", checked <-- keeping.signal.map(_(k)),
          onChange.mapToChecked --> (on => keeping.update(s => if on then s + k else s - k))), " ", keepLabel(k)))),
      div(cls := "row",
        button("Cancel", onClick --> (_ => resetting.set(false))),
        button("Reset", onClick --> { _ =>
          resetting.set(false)
          send(Commands.reset(chosenModel.now().orElse(run.map(_.plantModel)).getOrElse("uf-test"), tsText.now(), seedText.now(),
                              Some(chosen.now().getOrElse(bound(state.now()))).filter(_.nonEmpty), keeping.now()))
        })))

  private def drawer: HtmlElement =
    div(cls := "drawer",
      detailsTag(
        summaryTag("Parameters..."),
        notice(Area.Parameters),
        h3("Plant model"),
        div(children <-- signal.map(_.run.toVector.flatMap(_.plantSchema.specs)).split(_.name) { (name, spec, _) =>
          parameterRow(spec, signal.map(_.run.flatMap(_.plantParameters.byName.get(name))),
            v => run.foreach(r => send(Commands.parameter(r.plantSchema, "plant", name, v), Area.Parameters)))
        }),
        h3("Controller"),
        div(children <-- signal.map(_.run.toVector.flatMap(_.controllerSchema.specs)).split(_.name) { (name, spec, _) =>
          parameterRow(spec, signal.map(_.run.flatMap(_.controllerParameters.byName.get(name))),
            v => run.foreach(r => send(Commands.parameter(r.controllerSchema, "controller", name, v), Area.Parameters)))
        })))

  /** The recorded runs, as `/api/runs` listed them last. */
  private val recorded = Var(Vector.empty[RecordedRun])

  /** The two runs chosen, by id as text: empty until chosen. */
  private val comparing = Var(("", ""))

  /** The columns chosen. */
  private val picked = Var(Set.empty[String])

  /** The comparison drawn last, as the render tests read it. */
  private val compared = Var(Option.empty[Figure])

  /** The comparison drawn last, if any. */
  private[ui] def comparison: Option[Figure] = compared.now()

  private def refusedIn(area: Area, reason: String): Unit = state.update(_.copy(error = Some(Notice(area, reason))))

  /** Lists the recorded runs, the last two chosen if none is. */
  private def listRuns(): Unit =
    answered(Area.Compare, http.get("/api/runs")) { (status, body) =>
      Try(read[Vector[RecordedRun]](body)).toOption.filter(_ => status == 200) match
        case Some(runs) =>
          recorded.set(runs)
          val ids = runs.map(_.id.toString)
          comparing.update((a, b) => if ids.contains(a) && ids.contains(b) then (a, b)
                                     else (ids.takeRight(2).headOption.getOrElse(""), ids.lastOption.getOrElse("")))
          state.update(_.copy(error = None))
        case None => refusedIn(Area.Compare, Commands.reason(body))
    }

  /** A series the server answered, or its reason. */
  private def series(status: Int, body: String): Either[String, RunSeries] =
    if status == 200 then Try(read[RunSeries](body)).toOption.toRight("the server's series could not be read")
    else Left(Commands.reason(body))

  /** Fetches the chosen columns of both runs and draws them on one chart. */
  private def compare(): Unit =
    val columns = run.fold(Vector.empty[String])(Compare.columns).filter(picked.now())
    val (a, b)  = comparing.now()
    a.toLongOption.zip(b.toLongOption).filter(_ => columns.nonEmpty) match
      case None => refusedIn(Area.Compare, "choose two runs and at least one variable")
      case Some((first, second)) =>
        http.get(Compare.seriesUrl(first, columns)).zip(http.get(Compare.seriesUrl(second, columns))).onComplete {
          case Success(((s1, b1), (s2, b2))) =>
            series(s1, b1).flatMap(x => series(s2, b2).map(Compare.figure(x, _))) match
              case Right(figure) =>
                compared.set(Some(figure))
                state.update(_.copy(error = None))
                drawComparison(figure)
              case Left(reason) => refusedIn(Area.Compare, reason)
          case Failure(e) => unanswered(Area.Compare, e)
        }

  /** Draws a comparison, where Plotly is loaded: the render tests read [[comparison]] instead. */
  private def drawComparison(figure: Figure): Unit =
    Option(dom.document.getElementById("compare-chart")).filter(_ => js.typeOf(js.Dynamic.global.Plotly) != "undefined")
      .foreach { root =>
        Plotly.react(root, figure.traces.map(Chart.plotly(_, figure.view)).toJSArray, js.JSON.parse(figure.layout.render()),
                     js.Dynamic.literal(responsive = true, displaylogo = false))
        ()
      }

  /** Chooses one of the two runs. */
  private def runChooser(get: ((String, String)) => String, set: ((String, String), String) => (String, String)): HtmlElement =
    select(onChange.mapToValue --> (v => comparing.update(set(_, v))),
      children <-- recorded.signal.map(_.map(r =>
        option(value := r.id.toString, Compare.label(r), selected <-- comparing.signal.map(get(_) == r.id.toString)))))

  /** Two recorded runs on one chart: listed from the database, aligned on each run's first cycle. */
  private def compareDrawer: HtmlElement =
    val noDatabase = signal.map(_.run.forall(_.database.isEmpty))
    div(cls := "drawer",
      detailsTag(
        summaryTag("Compare runs..."),
        notice(Area.Compare),
        p(child.text <-- noDatabase.map(none =>
          if none then "Recorded runs are compared from a database: the server could not open it, and its console says why."
          else "Two recorded runs on one chart, in % of range, from each run's first cycle; the second run dashed.")),
        div(cls := "row",
          button("List runs", disabled <-- noDatabase, onClick --> (_ => listRuns())),
          runChooser(_._1, (p, v) => (v, p._2)), runChooser(_._2, (p, v) => (p._1, v)),
          button("Compare", disabled <-- recorded.signal.map(_.isEmpty), onClick --> (_ => compare()))),
        div(cls := "row", children <-- signal.map(_.run.toVector.flatMap(Compare.columns)).distinct.map(_.map(c =>
          label(input(typ := "checkbox", checked <-- picked.signal.map(_(c)),
                      onChange.mapToChecked --> (on => picked.update(s => if on then s + c else s - c))), " ", c)))),
        div(idAttr := "compare-chart", cls := "chart")))

  private def centre: HtmlElement =
    div(cls := "centre",
      div(cls := "row",
        ChartView.values.toSeq.map(v => button(if v == ChartView.Overlay then "Overlay" else "Small multiples",
          cls <-- signal.map(s => onOff(s.view == v)), onClick --> (_ => state.update(_.copy(view = v)))))),
      div(idAttr := "chart", cls := "chart", onMountCallback(ctx => fit(ctx.thisNode.ref))),
      notice(Area.Run),
      ul(cls := "events", children <-- signal.map(_.events.takeRight(8).reverse.map(e => li(s"${e.source}: ${e.message}")))))

  /** The whole page. */
  def app: HtmlElement =
    div(cls := "aiace", topBar, div(cls := "body", plantPanel, centre, controllerPanel), drawer, compareDrawer, resetDialog)

  /** Renders the page into `root`, fetches the state, follows the stream and redraws the chart on a clock.
   *
   *  @param root the page's container
   */
  def start(root: dom.Element): Unit =
    render(root, app)
    refresh()
    listen()
    dom.window.setInterval(() => tick(), TickMillis)
    ()
