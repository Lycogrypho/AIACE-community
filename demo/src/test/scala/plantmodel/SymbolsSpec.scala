package it.grypho.scala.aiace
package plantmodel

import org.scalatest.flatspec.AnyFlatSpec
import org.w3c.dom.{Element, Node, NodeList}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import javax.xml.parsers.{DocumentBuilder, DocumentBuilderFactory}
import scala.util.Using

/** The P&ID symbol library, `docs/pid/symbols.svg` (AIACE F_0035), holds to the conventions its header states: a live P&ID
 *  drawn from it reads them; and uf-test's drawing, `plantmodel/uf-test.svg`, gives the page every variable. */
class SymbolsSpec extends AnyFlatSpec:

  private val Svg      = "http://www.w3.org/2000/svg"
  private val Inkscape = "http://www.inkscape.org/namespaces/inkscape"

  /** The file, found from the working directory up: sbt runs the tests from the build's root or a project's. */
  private val file: Path =
    Iterator.iterate(Path.of("").toAbsolutePath)(_.getParent).takeWhile(_ != Path.of("").toAbsolutePath.getRoot)
      .map(_.resolve("docs/pid/symbols.svg")).find(Files.isRegularFile(_))
      .getOrElse(fail("docs/pid/symbols.svg not found above the working directory"))

  private def elements(list: NodeList): Vector[Element] =
    (0 until list.getLength).map(list.item).collect { case e: Element => e }.toVector

  private def parser: DocumentBuilder =
    val factory = DocumentBuilderFactory.newInstance()
    factory.setNamespaceAware(true)
    factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true)
    factory.newDocumentBuilder()

  private lazy val root: Element = parser.parse(file.toFile).getDocumentElement

  private lazy val symbols: Vector[Element] =
    elements(root.getElementsByTagNameNS(Svg, "g")).filter(_.getAttribute("class").split(' ').contains("symbol"))

  private def classes(e: Element): Set[String] = e.getAttribute("class").split(' ').filter(_.nonEmpty).toSet

  "The symbol library" should "be an SVG of named symbols, each id unique and in kebab case" in {
    assert(root.getLocalName == "svg" && root.getNamespaceURI == Svg)
    val ids = symbols.map(_.getAttribute("id"))
    assert(symbols.size >= 50, symbols.size)
    assert(ids.distinct.size == ids.size, ids.diff(ids.distinct))
    val bad = ids.filterNot(_.matches("[a-z][a-z0-9]*(-[a-z0-9]+)*"))
    assert(bad.isEmpty, bad)
  }

  it should "name each symbol in words, alike in its label, its title and its caption" in {
    val captions = elements(root.getElementsByTagNameNS(Svg, "text")).filter(classes(_)("caption")).map(_.getTextContent).toSet
    val wrong = symbols.filterNot { g =>
      val label = g.getAttributeNS(Inkscape, "label")
      val title = elements(g.getElementsByTagNameNS(Svg, "title")).headOption.map(_.getTextContent)
      label.nonEmpty && title.contains(label) && captions(label)
    }.map(_.getAttribute("id"))
    assert(wrong.isEmpty, wrong)
  }

  it should "carry the elements of uf-test and of the planned plant models" in {
    val ids = symbols.map(_.getAttribute("id")).toSet
    val uf  = Set("centrifugal-pump", "control-valve", "membrane-module", "tank-open", "flow-transmitter", "pressure-transmitter")
    val bio = Set("bioreactor", "agitator", "sparger", "peristaltic-pump", "ph-analyser", "dissolved-oxygen-analyser", "temperature-transmitter")
    val hvac = Set("fan", "damper", "control-damper", "heating-coil", "cooling-coil", "humidifier", "air-filter", "vav-box", "duct", "humidity-transmitter")
    val r2r = Set("unwind-roll", "rewind-roll", "idler-roll", "driven-roll", "nip-rolls", "dancer-roll", "load-cell-roll", "tension-transmitter", "web")
    val missing = (uf ++ bio ++ hvac ++ r2r).diff(ids)
    assert(missing.isEmpty, missing)
  }

  it should "give the live P&ID its hooks: a value placeholder on every instrument and actuator, the alarm on the membrane" in {
    def hooks(id: String, cls: String) =
      symbols.find(_.getAttribute("id") == id).toVector.flatMap(g => elements(g.getElementsByTagNameNS(Svg, "*"))).count(e => classes(e)(cls))
    val valued = Vector("flow-transmitter", "pressure-transmitter", "control-valve", "centrifugal-pump", "control-damper", "motor")
    val noValue = valued.filter(hooks(_, "aiace-value") != 1)
    assert(noValue.isEmpty, noValue)
    assert(hooks("membrane-module", "aiace-alarm") == 1)
    val texts = elements(root.getElementsByTagNameNS(Svg, "*")).filter(e => classes(e)("aiace-value") || classes(e)("aiace-tag"))
    assert(texts.forall(_.getLocalName == "text"), "the page writes into text elements only")
  }

  private def descendants(e: Element, cls: String): Vector[Element] =
    elements(e.getElementsByTagNameNS(Svg, "*")).filter(classes(_)(cls))

  /** The groups around `e`, nearest first. */
  private def groups(e: Element): Vector[Element] =
    Iterator.unfold(e: Node)(n => Option(n.getParentNode).map(p => (p, p)))
      .collect { case g: Element if g.getLocalName == "g" => g }.toVector

  /** The variable a value placeholder shows, as the page binds it (AIACE DesignNotes 9.2): among the groups around it, up to
   *  the nearest one with its own tag, the first whose tag or id names a variable.
   */
  private def bound(value: Element, names: Set[String]): Option[String] =
    def tag(g: Element) = descendants(g, "aiace-tag").find(groups(_).headOption.contains(g)).map(_.getTextContent.trim)
    val around = groups(value)
    val symbol = around.indexWhere(tag(_).isDefined)
    (if symbol < 0 then around else around.take(symbol + 1)).iterator
      .flatMap(g => tag(g).filter(names).orElse(Some(g.getAttribute("id")).filter(names))).nextOption()

  "uf-test's P&ID" should "show every variable in one value placeholder, bound by tag or id, and carry the membrane's alarm" in {
    def resource(name: String) =
      Option(getClass.getResourceAsStream(s"/plantmodel/$name")).getOrElse(fail(s"plantmodel/$name not on the classpath"))
    val drawing = Using.resource(resource("uf-test.svg"))(parser.parse).getDocumentElement
    val text    = Using.resource(resource("uf-test.json"))(in => String(in.readAllBytes(), StandardCharsets.UTF_8))
    val kind    = EquationKind.load(text).fold(f => fail(f.mkString("; ")), identity)
    val names   = kind.mvs.map(_.name) ++ kind.pvs.map(_.name)
    val values  = descendants(drawing, "aiace-value")
    val shown   = values.flatMap(bound(_, names.toSet))
    assert(shown.sorted == names.sorted, shown)
    assert(values.forall(_.getLocalName == "text"), "the page writes into text elements only")
    val alarmed = descendants(drawing, "aiace-alarm").flatMap(groups(_).map(_.getAttribute("id")))
    assert(alarmed.contains("membrane_break"), alarmed)
  }
