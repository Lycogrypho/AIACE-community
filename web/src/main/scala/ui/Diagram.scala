package it.grypho.scala.aiace
package ui

import org.scalajs.dom

/** The live P&ID (AIACE F_0035, AIACE DesignNotes 9.2): a plant model's SVG drawing, inlined in the plant panel and filled from the
 *  latest cycle. A symbol binds by the text of its `aiace-tag` or by its group's id; its `aiace-value` shows the MV
 *  as applied or the PV as transmitted, in its unit, and "-" when it names no variable or no cycle has run. An
 *  `aiace-alarm` shape is marked `on` while the alarm a group around it names by its id is raised.
 */
object Diagram:

  /** Whether a diagram is drawn live: an SVG; any other picture is shown as an image.
   *
   *  @param name the diagram's file name, if the plant model ships one
   */
  def live(name: Option[String]): Boolean = name.exists(_.endsWith(".svg"))

  /** What each variable shows, by name: MVs as applied, PVs as transmitted, at the latest cycle, in their units.
   *
   *  @param s the page's state
   */
  def readings(s: PageState): Map[String, String] =
    val shown = for
      r                   <- s.run.toVector
      c                   <- s.window.lastOption.toVector
      (variables, values) <- Vector(r.mvs -> c.applied, r.pvs -> c.transmitted)
      d                   <- variables
      v                   <- values.get(d.name).toVector
    yield d.name -> s"${Chart.render(v)} ${d.unit}".trim
    shown.toMap

  /** A drawing bound once, when it is loaded (AIACE F_0230): each value placeholder with the names it may show, nearest
   *  first; each alarm shape with the ids of the groups around it.
   *
   *  @param values the placeholders and their candidate names
   *  @param alarms the alarm shapes and their groups' ids
   */
  final case class Binding(values: Vector[(dom.Element, Vector[String])], alarms: Vector[(dom.Element, Vector[String])])

  /** Binds the drawing inlined under `root`: a placeholder's candidates are, among the groups around it up to the
   *  nearest with its own tag, each group's tag then its id; the first that names a variable is shown.
   *
   *  @param root the element holding the drawing
   */
  def bind(root: dom.Element): Binding =
    def candidates(v: dom.Element): Vector[String] =
      val around = groups(v)
      val symbol = around.indexWhere(tag(_).isDefined)
      (if symbol < 0 then around else around.take(symbol + 1)).flatMap(g => tag(g).toVector ++ Some(id(g)).filter(_.nonEmpty))
    Binding(all(root, ".aiace-value").map(v => v -> candidates(v)), all(root, ".aiace-alarm").map(a => a -> groups(a).map(id)))

  /** Writes the state into a bound drawing: only the texts and classes, a text only when it changed.
   *
   *  @param b the drawing, bound
   *  @param s the page's state
   */
  def fill(b: Binding, s: PageState): Unit =
    val shown  = readings(s)
    val raised = s.raisedAlarms.toSet
    b.values.foreach { (v, names) =>
      val text = names.find(shown.contains).fold("-")(shown)
      if v.textContent != text then v.textContent = text
    }
    b.alarms.foreach((a, ids) => if ids.exists(raised) then a.classList.add("on") else a.classList.remove("on"))

  /** Whether an attribute's name is a link: `href`, or a prefixed one such as `xlink:href`. */
  private def link(name: String): Boolean =
    val n = name.trim.toLowerCase
    n == "href" || n.endsWith(":href")

  /** Whether an attribute may run code: an event handler, or a link to `javascript:`. */
  private def active(a: dom.Attr): Boolean =
    a.name.toLowerCase.startsWith("on") ||
      (link(a.name) && a.value.filterNot(_.isWhitespace).toLowerCase.startsWith("javascript:"))

  /** Whether an element is never kept: it runs code, embeds a page, or animates a link - an `animate` or `set` could
   *  give one a `javascript:` target after the attributes were checked (AIACE F_0247).
   */
  private def dropped(e: dom.Element): Boolean =
    val name = e.localName.toLowerCase
    Inert(name) || (Animations(name) && Option(e.getAttribute("attributeName")).exists(link))

  /** A served drawing made safe to inline (AIACE F_0230): parsed as an SVG document, its `script` and `foreignObject`
   *  elements and the animations of its links removed, its event handlers and `javascript:` links dropped, then
   *  imported into the page; or why not.
   *
   *  @param text the drawing's text
   */
  def sanitized(text: String): Either[String, dom.Element] =
    val doc  = new dom.DOMParser().parseFromString(text, dom.MIMEType.`image/svg+xml`)
    val root = doc.documentElement
    if root.getElementsByTagName("parsererror").length > 0 || !root.localName.equalsIgnoreCase("svg") then
      Left("not an SVG drawing")
    else
      val elements = all(root, "*")
      elements.filter(dropped).foreach(e => Option(e.parentNode).foreach(_.removeChild(e)))
      (root +: elements).foreach { e =>
        (0 until e.attributes.length).map(e.attributes.item(_)).filter(active).map(_.name).foreach(e.removeAttribute)
      }
      Right(dom.document.importNode(root, true).asInstanceOf[dom.Element])

  /** The elements a drawing never keeps, by local name in lower case: they run code or embed a page. */
  private val Inert: Set[String] = Set("script", "foreignobject")

  /** The elements that change an attribute over time, by local name in lower case. */
  private val Animations: Set[String] = Set("animate", "set")

  private def all(root: dom.Element, selector: String): Vector[dom.Element] =
    val list = root.querySelectorAll(selector)
    (0 until list.length).map(list(_)).toVector

  /** The groups around `e`, nearest first. */
  private def groups(e: dom.Element): Vector[dom.Element] =
    Iterator.unfold(e)(x => Option(x.parentNode).collect { case p: dom.Element => (p, p) })
      .filter(_.tagName.equalsIgnoreCase("g")).toVector

  private def id(e: dom.Element): String = Option(e.getAttribute("id")).getOrElse("")

  /** A group's own tag: one whose nearest group it is. */
  private def tag(g: dom.Element): Option[String] =
    all(g, ".aiace-tag").find(groups(_).headOption.contains(g)).map(_.textContent.trim)
