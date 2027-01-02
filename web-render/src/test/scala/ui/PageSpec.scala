package it.grypho.scala.aiace
package ui

import com.raquo.laminar.api.L.render
import contract.*
import org.scalajs.dom
import org.scalatest.Assertion
import org.scalatest.flatspec.AsyncFlatSpec
import protocol.*
import upickle.default.write

import scala.collection.mutable.ArrayBuffer
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js

import Fixtures.*

/** The page rendered in jsdom: what it shows for a state, and what each control posts. The server is a
 *  stub that serves the given state and records every post.
 */
class PageSpec extends AsyncFlatSpec:

  implicit override def executionContext: ExecutionContext = scala.scalajs.concurrent.JSExecutionContext.queue

  private final class StubHttp(state: RunState) extends Http:
    val posted = ArrayBuffer.empty[(String, String)]
    var answer: (Int, String) = (200, "{\"ok\":true}")
    var down = false
    /** What a GET of another URL than the state answers, by URL. */
    var gets: Map[String, (Int, String)] = Map.empty
    def get(url: String): Future[(Int, String)] = Future.successful(gets.getOrElse(url, (200, write(state))))
    def post(url: String, body: String): Future[(Int, String)] =
      posted += url -> body
      if down then Future.failed(RuntimeException("connection refused")) else Future.successful(answer)

  /** Lets the page's futures and Laminar's updates run. */
  private def settle: Future[Unit] =
    val p = Promise[Unit]()
    js.timers.setTimeout(30)(p.success(()))
    p.future

  /** Lets the page settle, then checks. */
  private def later(check: => Assertion): Future[Assertion] = settle.map(_ => check)

  private def mount(state: RunState): (dom.Element, StubHttp) =
    Page.reset()
    val stub = StubHttp(state)
    Page.http = stub
    val root = dom.document.createElement("div")
    dom.document.body.appendChild(root)
    render(root, Page.app)
    Page.refresh()
    (root, stub)

  private def all(root: dom.Element, selector: String): Vector[dom.Element] =
    val list = root.querySelectorAll(selector)
    (0 until list.length).map(list(_)).toVector

  private def button(root: dom.Element, text: String): Option[dom.html.Element] =
    all(root, "button").find(_.textContent == text).map(_.asInstanceOf[dom.html.Element])

  /** The side panel whose title is `title`. */
  private def panel(root: dom.Element, title: String): Option[dom.Element] =
    all(root, ".panel").find(p => Option(p.querySelector("h2")).exists(_.textContent == title))

  /** The input of the row whose name is `name`. */
  private def rowInput(root: dom.Element, name: String): Option[dom.html.Input] =
    all(root, ".row").find(r => Option(r.querySelector(".name")).exists(_.textContent == name))
      .flatMap(r => Option(r.querySelector("input"))).map(_.asInstanceOf[dom.html.Input])

  private def change(input: dom.html.Input, value: String): Unit =
    input.value = value
    input.dispatchEvent(dom.Event("change"))

  "The page" should "draw the run's panels from the state it fetched" in {
    val (root, _) = mount(runState())
    later {
      val text = root.textContent
      assert(Seq("Ultrafiltration pilot", "Manipulated variables", "Process variables", "No controller bound",
                 "Parameters...", "P1", "FCV2", "FT2", "PT1", "LpA").forall(text.contains), text)
      assert(Seq("Start", "Process", "Learn", "Control", "Hybrid", "Auto", "Manual").forall(button(root, _).isDefined))
    }
  }

  // jsdom has neither a layout nor Plotly: the observer and the library are stubs, and the test says when the box changes.
  it should "redraw the chart to its box when the box changes size, once there is a chart in it" in {
    val resized  = ArrayBuffer.empty[js.Any]
    var changed  = Vector.empty[() => Unit]
    // A `this` function, which `new` accepts.
    val observer: js.ThisFunction1[js.Any, js.Function0[Unit], js.Object] = (_, callback) =>
      val observe: js.Function1[js.Any, Unit] = _ => changed = changed :+ (() => callback())
      js.Dynamic.literal(observe = observe, disconnect = (() => ()): js.Function0[Unit])
    val resize: js.Function1[js.Any, Unit] = root => { resized += root; () }
    val window = dom.window.asInstanceOf[js.Dynamic]
    window.ResizeObserver = observer
    window.Plotly = js.Dynamic.literal(Plots = js.Dynamic.literal(resize = resize))
    val (root, _) = mount(runState())
    later {
      val chart = root.querySelector("#chart")
      changed.foreach(_())
      val before = resized.size
      chart.classList.add("js-plotly-plot")
      changed.foreach(_())
      js.special.delete(window, "ResizeObserver")
      js.special.delete(window, "Plotly")
      assert(before == 0 && resized.toVector == Vector(chart), s"$before resized before a chart was drawn, ${resized.size} in all")
    }
  }

  it should "draw no P&ID for a plant model without a diagram, and a picture for one that has it" in {
    val (bare, _) = mount(runState().copy(diagram = None))
    later(assert(all(bare, ".pid").isEmpty, "a P&ID drawn without a diagram")).flatMap { _ =>
      val (root, _) = mount(runState().copy(diagram = Some("uf-test.png")))
      later(assert(all(root, "img.pid").map(_.getAttribute("src")) == Vector("/api/diagram")))
    }
  }

  it should "mark the phase, the mode and the station in force - a mode only with a controller bound" in {
    val (bare, _) = mount(runState())
    later(assert(button(bare, "Control").exists(_.className == ""), "a mode marked with no controller to run it")).flatMap { _ =>
      val (root, _) = mount(runState().copy(controller = Some("hold")))
      later {
        assert(button(root, "Process").exists(_.className == "on") && button(root, "Start").exists(_.className == ""))
        assert(button(root, "Control").exists(_.className == "on") && button(root, "Manual").exists(_.className == "on"))
      }
    }
  }

  it should "post the command of a clicked button" in {
    val (root, stub) = mount(runState())
    settle.flatMap { _ =>
      button(root, "Pause").foreach(_.click())
      button(root, "Start").foreach(_.click())
      later {
        val bodies = stub.posted.filter(_._1 == "/api/command").map(_._2).toVector
        assert(bodies.exists(_.contains("Pause")), bodies)
        assert(bodies.exists(b => b.contains("EnterPhase") && b.contains("Start")), bodies)
      }
    }
  }

  it should "post an operator MV typed in Manual, and refuse one out of range without posting" in {
    val (root, stub) = mount(runState())
    settle.flatMap { _ =>
      rowInput(root, "FCV2").foreach(change(_, "80"))
      settle.flatMap { _ =>
        val before = stub.posted.size
        rowInput(root, "FCV2").foreach(change(_, "120"))
        later {
          assert(stub.posted.exists((u, b) => u == "/api/command" && b.contains("SetManualMv") && b.contains("80")), stub.posted)
          assert(stub.posted.size == before, "an MV out of range is refused before it is posted")
          assert(Page.current.error.exists(_.text.contains("outside")), Page.current.error)
          assert(root.textContent.contains("outside"))
        }
      }
    }
  }

  it should "disable the operator's MVs in Auto" in {
    val (root, _) = mount(runState(Station.Auto))
    later(assert(rowInput(root, "FCV2").exists(_.disabled) && rowInput(root, "P1").exists(_.disabled)))
  }

  it should "offer each MV its own station, its value the operator's while in manual in Auto" in {
    val (root, stub) = mount(runState(Station.Auto).copy(manualMvs = Vector("FCV2")))
    def toggle(name: String) =
      all(root, ".row").find(r => Option(r.querySelector(".name")).exists(_.textContent == name))
        .flatMap(r => Option(r.querySelector("button"))).map(_.asInstanceOf[dom.html.Button])
    settle.flatMap { _ =>
      assert(rowInput(root, "FCV2").exists(!_.disabled) && rowInput(root, "P1").exists(_.disabled))
      assert(toggle("FCV2").exists(_.classList.contains("on")) && toggle("P1").exists(!_.classList.contains("on")))
      toggle("P1").foreach(_.click())
      toggle("FCV2").foreach(_.click())
      later {
        val bodies = stub.posted.filter(_._1 == "/api/command").map(_._2).toVector
        assert(bodies.exists(b => b.contains("SetMvStation") && b.contains("P1") && b.contains("Manual")), bodies)
        assert(bodies.exists(b => b.contains("SetMvStation") && b.contains("FCV2") && b.contains("Auto")), bodies)
      }
    }
  }

  it should "disable the modes and the station until a controller is bound, and say how to bind one" in {
    val controls = Seq("Learn", "Control", "Hybrid", "Auto", "Manual")
    def disabled(root: dom.Element, n: String) = button(root, n).exists(_.asInstanceOf[dom.html.Button].disabled)
    val (bare, _) = mount(runState())
    later {
      assert(controls.forall(disabled(bare, _)), controls.filterNot(disabled(bare, _)))
      assert(bare.textContent.contains("choose a controller beside Reset and press Reset"), bare.textContent)
    }.flatMap { _ =>
      val (root, _) = mount(runState().copy(controller = Some("hold")))
      later(assert(controls.forall(!disabled(root, _)), controls.filter(disabled(root, _))))
    }
  }

  it should "say when the controller chosen beside Reset is not the one bound" in {
    val (bare, _) = mount(runState())
    def kinds = all(bare, "select").find(_.textContent.contains("no controller")).map(_.asInstanceOf[dom.html.Select])
    settle.flatMap { _ =>
      assert(Option(bare.querySelector(".pending")).isEmpty)
      assert(kinds.exists(_.options.toSeq.map(_.textContent) == Seq("Hold", "PID", "no controller")), kinds.map(_.textContent))
      kinds.foreach { s => s.value = "pid"; s.dispatchEvent(dom.Event("change")) }
      later(assert(Option(bare.querySelector(".pending")).exists(_.textContent.contains("Reset")))).flatMap { _ =>
        val (bound, _) = mount(runState().copy(controller = Some("hold")))
        later(assert(Option(bound.querySelector(".pending")).isEmpty))
      }
    }
  }

  it should "keep the scenario chosen while the state changes" in {
    val (root, _) = mount(runState())
    def chooser = all(root, "select").find(_.textContent.contains("scenario...")).map(_.asInstanceOf[dom.html.Select])
    settle.flatMap { _ =>
      chooser.foreach { s => s.value = "nominal-day"; s.dispatchEvent(dom.Event("change")) }
      Page.receive(message(Vector(cycle(0))))
      Page.refresh()
      Page.receive(message(Vector(cycle(1))))
      later(assert(chooser.exists(_.value == "nominal-day"), chooser.map(_.value)))
    }
  }

  it should "answer the controller's commands in its panel, and offer Autotune only with a model" in {
    val (root, stub) = mount(runState().copy(controller = Some("hold")))
    def autotune = button(root, "Autotune").map(_.asInstanceOf[dom.html.Button])
    def status(ready: Boolean) = cycle(0).copy(status = Some(ControllerStatus("exciting", None, "", ready)))
    settle.flatMap { _ =>
      Page.receive(message(Vector(status(ready = false))))
      later(assert(autotune.exists(b => b.disabled && b.title.contains("Learn")), autotune.map(_.title))).flatMap { _ =>
        Page.receive(message(Vector(status(ready = true))))
        stub.answer = (400, "{\"error\": \"autotuning is already running\"}")
        settle.flatMap { _ =>
          autotune.foreach(_.click())
          later {
            assert(panel(root, "Controller").exists(_.textContent.contains("autotuning is already running")),
                   panel(root, "Controller").map(_.textContent))
            assert(!all(root, ".centre .error").exists(_.textContent.contains("already running")), "not under the chart")
          }
        }
      }
    }
  }

  it should "show autotuning's progress in the controller panel and the scenario playing in the top bar" in {
    val (root, _) = mount(runState().copy(controller = Some("hold")))
    settle.flatMap { _ =>
      Page.receive(message(Vector.empty, Vector(
        Event(EventSource.Controller, "autotune-started", "autotuning: at most 300 closed-loop simulations", ujson.Null),
        Event(EventSource.Scenario, "scenario", "nominal-day playing from cycle 90, stops at cycle 28890", ujson.Null))))
      later {
        assert(panel(root, "Controller").exists(_.textContent.contains("running")))
        assert(Option(root.querySelector(".topbar")).exists(_.textContent.contains("nominal-day playing from cycle 90")))
      }
    }
  }

  it should "lay out each parameter as name, value, field and unit, its description last and on the name" in {
    val (root, _) = mount(runState())
    later {
      val row = all(root, ".drawer .param").find(r => Option(r.querySelector(".name")).exists(_.textContent == "LpA"))
      val cells = row.toVector.flatMap(r => (0 until r.children.length).map(r.children(_)))
      val classes = cells.map(_.getAttribute("class"))
      assert(classes.take(5) == Vector("name", "value", "short", "unit", "description"), classes)
      assert(row.flatMap(r => Option(r.querySelector(".name"))).exists(_.getAttribute("title") == "permeability"))
      assert(cells.lastOption.exists(_.textContent == "permeability"))
    }
  }

  it should "offer a choice parameter's options to pick, the one in force selected" in {
    val order = ParameterSpec("priority", "", ParameterKind.Choice(Vector("dP > FT2 > FT1", "FT2 > dP > FT1")),
                              ParameterValue.Choice("dP > FT2 > FT1"), "the order")
    val withChoice = ParameterSchema(schema.specs :+ order)
    val (root, _) = mount(runState().copy(controllerSchema = withChoice, controllerParameters = withChoice.defaults))
    later {
      val row = all(root, ".drawer .param").find(r => Option(r.querySelector(".name")).exists(_.textContent == "priority"))
      val options = row.toVector.flatMap(all(_, "option")).map(o => (o.textContent, o.asInstanceOf[dom.html.Option].selected))
      assert(options == Vector(("dP > FT2 > FT1", true), ("FT2 > dP > FT1", false)), options)
      assert(row.exists(r => Option(r.querySelector("input")).isEmpty), "picked, not typed")
    }
  }

  it should "offer the PID beside Reset, and bind it when chosen" in {
    val (root, stub) = mount(runState())
    settle.flatMap { _ =>
      val chooser = all(root, "select").find(s => all(s, "option").exists(_.getAttribute("value") == "pid"))
      assert(chooser.isDefined, "no PID among the controllers")
      def choose(id: String) = chooser.foreach { s =>
        s.asInstanceOf[dom.html.Select].value = id
        s.dispatchEvent(new dom.Event("change"))
      }
      choose("pid")
      button(root, "Reset...").foreach(_.click())
      button(root, "Reset").foreach(_.click())
      later {
        val bodies = stub.posted.filter(_._1 == "/api/command").map(_._2).toVector
        // The page's choice outlives this mount: back to the default for the suites after.
        choose("hold")
        assert(bodies.exists(b => b.contains("Reset") && b.contains("pid")), bodies)
      }
    }
  }

  it should "bind the chosen controller when Reset is clicked" in {
    val (root, stub) = mount(runState())
    settle.flatMap { _ =>
      // Unbound, the selector stands at "no controller": choose one first.
      all(root, "select").find(_.textContent.contains("no controller")).map(_.asInstanceOf[dom.html.Select])
        .foreach { s => s.value = "hold"; s.dispatchEvent(dom.Event("change")) }
      button(root, "Reset...").foreach(_.click())
      button(root, "Reset").foreach(_.click())
      later {
        val bodies = stub.posted.filter(_._1 == "/api/command").map(_._2).toVector
        assert(bodies.exists(b => b.contains("Reset") && b.contains("hold")), bodies)
      }
    }
  }

  it should "offer the plant models beside Reset when the server offers more than one, and run the chosen one" in {
    val (single, _) = mount(runState())
    settle.flatMap { _ =>
      assert(Option(single.querySelector("select.plant-models")).isEmpty)
      val (root, stub) = mount(runState().copy(plantModels = Vector("uf-test", "uf-twin")))
      settle.flatMap { _ =>
        val models = Option(root.querySelector("select.plant-models")).map(_.asInstanceOf[dom.html.Select])
        assert(models.exists(_.options.toSeq.map(_.textContent) == Seq("uf-test", "uf-twin")), models.map(_.textContent))
        models.foreach { s => s.value = "uf-twin"; s.dispatchEvent(dom.Event("change")) }
        button(root, "Reset...").foreach(_.click())
        button(root, "Reset").foreach(_.click())
        later {
          val bodies = stub.posted.filter(_._1 == "/api/command").map(_._2).toVector
          assert(bodies.exists(b => b.contains("Reset") && b.contains("uf-twin")), bodies)
        }
      }
    }
  }

  it should "ask what Reset keeps, remember it, and send nothing on Cancel" in {
    val (root, stub) = mount(runState())
    def dialog = Option(root.querySelector(".dialog")).map(_.asInstanceOf[dom.html.Element])
    def box(text: String) = all(root, ".dialog label").find(_.textContent.contains(text))
      .flatMap(l => Option(l.querySelector("input"))).map(_.asInstanceOf[dom.html.Input])
    def resets = stub.posted.filter((u, b) => u == "/api/command" && b.contains("Reset")).map(_._2).toVector
    settle.flatMap { _ =>
      assert(dialog.exists(_.style.display == "none"), "closed until asked")
      button(root, "Reset...").foreach(_.click())
      later {
        assert(dialog.exists(_.style.display != "none") && all(root, ".dialog a").exists(_.getAttribute("href") == "/api/export"))
        assert(Seq("setpoints", "operator MVs", "controller parameters", "plant model parameters", "identified model")
          .forall(t => box(t).exists(_.checked)))
        assert(all(root, "label").exists(l => l.textContent.contains("Load scenario") && Option(l.querySelector("input[type=file]")).isDefined),
               "an operator's scenario is uploaded beside Play")
      }.flatMap { _ =>
        box("operator MVs").foreach(_.click())
        button(root, "Cancel").foreach(_.click())
        later(assert(resets.isEmpty && dialog.exists(_.style.display == "none"), resets)).flatMap { _ =>
          button(root, "Reset...").foreach(_.click())
          later(assert(box("operator MVs").exists(!_.checked) && box("setpoints").exists(_.checked), "remembered")).flatMap { _ =>
            button(root, "Reset").foreach(_.click())
            later {
              val sent = resets.lastOption.getOrElse("")
              assert(sent.contains("Setpoints") && sent.contains("PlantParameters") && !sent.contains("ManualMvs"), sent)
            }
          }
        }
      }
    }
  }

  it should "offer autotuning only with a controller bound, and post it when clicked" in {
    val (bare, _) = mount(runState())
    later(assert(button(bare, "Autotune").exists(_.asInstanceOf[dom.html.Button].disabled))).flatMap { _ =>
      val (root, stub) = mount(runState().copy(controller = Some("hold")))
      settle.flatMap { _ =>
        button(root, "Autotune").foreach(_.click())
        later(assert(stub.posted.exists((u, b) => u == "/api/command" && b.contains("Autotune")), stub.posted))
      }
    }
  }

  it should "show the server's reason when it refuses a command" in {
    val (root, stub) = mount(runState().copy(controller = Some("hold")))
    stub.answer = (400, "{\"error\": \"NoController\"}")
    settle.flatMap { _ =>
      button(root, "Auto").foreach(_.click())
      later(assert(panel(root, "Controller").exists(_.querySelector(".error").textContent == "NoController"),
                   panel(root, "Controller").map(_.textContent)))
    }
  }

  it should "show each CV's value and error, and apply the edited setpoints together" in {
    val (root, stub) = mount(runState().copy(controller = Some("hold")))
    def apply = button(root, "Apply").map(_.asInstanceOf[dom.html.Button])
    def field = all(root, ".panel .row").find(r => Option(r.querySelector(".name")).exists(_.textContent == "FT2")
                                         && r.textContent.contains("SP")).flatMap(r => Option(r.querySelector("input")))
                  .map(_.asInstanceOf[dom.html.Input])
    settle.flatMap { _ =>
      Page.receive(message(Vector(cycle(0))))
      later {
        val row = field.map(_.parentElement.textContent).getOrElse("")
        assert(row.contains("0.5200 m3/h") && row.contains("SP 0.6000") && row.contains("error 0.08000"), row)
        assert(apply.exists(_.disabled), "nothing to apply")
      }.flatMap { _ =>
        field.foreach { f => f.value = "0.7"; f.dispatchEvent(dom.Event("input")) }
        later(assert(field.exists(_.className.contains("edited")) && apply.exists(!_.disabled))).flatMap { _ =>
          apply.foreach(_.click())
          later {
            val bodies = stub.posted.filter(_._1 == "/api/command").map(_._2).toVector
            assert(bodies.count(_.contains("SetSetpoints")) == 1 && bodies.exists(_.contains("0.7")), bodies)
            assert(field.exists(f => f.value == "" && !f.className.contains("edited")), "cleared once taken")
          }
        }
      }
    }
  }

  it should "show a request the server did not answer, in the area that sent it" in {
    val (root, stub) = mount(runState().copy(controller = Some("hold")))
    stub.down = true
    settle.flatMap { _ =>
      button(root, "Auto").foreach(_.click())
      later(assert(panel(root, "Controller").exists(_.textContent.contains("the server did not answer: connection refused")),
                   panel(root, "Controller").map(_.textContent)))
    }
  }

  it should "say when the event stream has lost the server, and stop saying it once it is back" in {
    val (root, _) = mount(runState())
    def notice = Option(root.querySelector(".topbar .offline")).map(_.textContent)
    settle.flatMap { _ =>
      Page.connected(false)
      later(assert(notice.exists(_.contains("connection to the server lost")), notice)).flatMap { _ =>
        Page.connected(true)
        later(assert(notice.isEmpty, notice))
      }
    }
  }

  it should "compare two recorded runs on one chart, and say why it cannot without a database" in {
    val (root, stub) = mount(runState().copy(database = Some("Sqlite t.sqlite")))
    def column(run: Long, v: Double) =
      write(RunSeries(run, 1, Vector(0L, 1L), Vector(SeriesColumn("FT2", "FT2", "PV", "m3/h", ValueRange(0, 2), Vector(Some(v), None)))))
    stub.gets = Map(
      "/api/runs" -> (200, write(Vector(RecordedRun(1, "2026-12-07T10:00:00Z", "uf-test", Some("pid"), 2, None),
                                       RecordedRun(2, "2026-12-07T11:00:00Z", "uf-test", Some("pid"), 2, Some("step"))))),
      "/api/runs/1/series?names=FT2" -> (200, column(1, 0.5)),
      "/api/runs/2/series?names=FT2" -> (200, column(2, 1.0)))
    for
      _ <- settle
      _  = button(root, "List runs").foreach(_.click())
      _ <- settle
      _  = all(root, "label").find(_.textContent.trim == "FT2").flatMap(l => Option(l.querySelector("input")))
             .map(_.asInstanceOf[dom.html.Input]).foreach(_.click())
      _  = button(root, "Compare").foreach(_.click())
      _ <- settle
    yield
      assert(all(root, "option").map(_.textContent).exists(_.startsWith("#2 - 2026-12-07 11:00:00 - pid")))
      val drawn = Page.comparison.getOrElse(fail(s"nothing compared: ${root.textContent}"))
      assert(drawn.traces.map(t => (t.name, t.dash, t.y.head)) == Vector(("FT2 #1", "solid", 25.0), ("FT2 #2", "dash", 50.0)))
  }

  it should "refuse to list recorded runs without a database" in {
    val (root, _) = mount(runState().copy(database = None))
    later {
      assert(button(root, "List runs").exists(_.asInstanceOf[dom.html.Button].disabled))
      assert(root.textContent.contains("the server could not open it, and its console says why"))
    }
  }

  it should "show the stream's latest values and a raised alarm" in {
    val (root, _) = mount(runState())
    settle.flatMap { _ =>
      Page.receive(message(Vector(cycle(0, alarm = true))))
      later {
        assert(Option(root.querySelector(".alarm")).exists(_.textContent.contains("membrane_break")))
        assert(root.textContent.contains("65.00 %"), "P1's position from the stream")
        assert(root.textContent.contains("0.5200 m3/h"), "FT2 as transmitted")
      }
    }
  }

  /** A drawing with a symbol bound by its tag, one by its id, one naming no variable, and the membrane's alarm. */
  private val Drawing =
    """<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 100 100"><g id="layer1">""" +
      """<g id="pump" class="symbol"><text class="aiace-tag">P1</text><text class="aiace-value">0</text></g>""" +
      """<g id="FT2"><text class="aiace-value">0</text></g>""" +
      """<g id="tank"><text class="aiace-tag">TK1</text><text class="aiace-value">0</text></g>""" +
      """<g id="membrane_break"><rect class="body aiace-alarm" width="10" height="10"/></g></g></svg>"""

  it should "bring an SVG P&ID to life: a value by tag or by id, '-' where no variable, the alarm's shape on" in {
    val (root, stub) = mount(runState().copy(diagram = Some("uf-test.svg")))
    stub.gets = Map("/api/diagram" -> (200, Drawing))
    def value(group: String) = Option(root.querySelector(s"#$group .aiace-value")).map(_.textContent)
    settle.flatMap { _ =>
      Page.receive(message(Vector(cycle(0, alarm = true))))
      later {
        assert(Option(root.querySelector("img.pid")).isEmpty, "an SVG is drawn inline, not as an image")
        assert(value("pump").contains("65.00 %"), "P1 by its tag, as applied")
        assert(value("FT2").contains("0.5200 m3/h"), "FT2 by its id, as transmitted")
        assert(value("tank").contains("-"), "a tag naming no variable")
        assert(Option(root.querySelector("#membrane_break rect")).exists(_.getAttribute("class").split(' ').contains("on")))
      }
    }
  }

  it should "inline a drawing without its scripts, its event handlers or its javascript: links, still live" in {
    val hostile = Drawing.replace("""<g id="layer1">""",
      """<script>window.pwned = true</script><g id="layer1" onclick="window.pwned = true">""" +
      """<a href="javascript:window.pwned = true"><image href="x.png" onerror="window.pwned = true"/></a>""" +
      """<foreignObject><div xmlns="http://www.w3.org/1999/xhtml">x</div></foreignObject>""")
    val (root, stub) = mount(runState().copy(diagram = Some("uf-test.svg")))
    stub.gets = Map("/api/diagram" -> (200, hostile))
    settle.flatMap { _ =>
      Page.receive(message(Vector(cycle(0))))
      later {
        val box = Option(root.querySelector(".pid.live")).getOrElse(fail("no live P&ID"))
        val elements = all(box, "*")
        val handlers = elements.flatMap(e => (0 until e.attributes.length).map(e.attributes.item(_).name)).filter(_.toLowerCase.startsWith("on"))
        val links    = elements.flatMap(a => Option(a.getAttribute("href"))).filter(_.trim.toLowerCase.startsWith("javascript:"))
        val inert    = elements.map(_.localName.toLowerCase).filter(n => n == "script" || n == "foreignobject")
        assert(inert.isEmpty, box.innerHTML)
        assert(handlers.isEmpty && links.isEmpty, (handlers, links))
        assert(Option(box.querySelector("#pump .aiace-value")).map(_.textContent).contains("65.00 %"), "still filled")
      }
    }
  }

  it should "inline a drawing without the animations that would set a link, keeping the others" in {
    val hostile = Drawing.replace("""<g id="layer1">""",
      """<g id="layer1"><a id="trap"><set attributeName="href" to="javascript:window.pwned = true"/>""" +
      """<animate attributeName=" xlink:href" values="javascript:window.pwned = true" dur="1s"/>""" +
      """<animate id="blink" attributeName="opacity" values="0;1" dur="1s"/><text>x</text></a>""")
    val (root, stub) = mount(runState().copy(diagram = Some("uf-test.svg")))
    stub.gets = Map("/api/diagram" -> (200, hostile))
    settle.flatMap { _ =>
      Page.receive(message(Vector(cycle(0))))
      later {
        val box     = Option(root.querySelector(".pid.live")).getOrElse(fail("no live P&ID"))
        val targets = all(box, "*").filter(e => Set("set", "animate")(e.localName.toLowerCase))
                                   .flatMap(e => Option(e.getAttribute("attributeName")).map(_.trim))
        assert(targets.toVector == Vector("opacity"), box.innerHTML)
        assert(Option(box.querySelector("#trap text")).isDefined, "the link's content stays")
        assert(Option(box.querySelector("#pump .aiace-value")).map(_.textContent).contains("65.00 %"), "still filled")
      }
    }
  }

  it should "say so when the drawing is not an SVG document" in {
    val (root, stub) = mount(runState().copy(diagram = Some("uf-test.svg")))
    stub.gets = Map("/api/diagram" -> (200, "<html><body>not a drawing"))
    later {
      assert(Option(root.querySelector(".pid.live")).exists(_.children.length == 0))
      assert(root.textContent.contains("the P&ID could not be loaded"), root.textContent)
    }
  }
