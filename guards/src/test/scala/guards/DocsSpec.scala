package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

/** The documentation folder: plain Markdown read on GitHub, so nothing builds it and nothing would notice a
 *  page renamed or an image moved - this does. Every relative link and image of the pages must resolve, and the README
 *  must lead to each page.
 */
class DocsSpec extends AnyFlatSpec:

  // The tests may run in the build root or in guards/.
  private val root: Path = Seq(Paths.get("."), Paths.get("..")).find(p => Files.exists(p.resolve("README.md")))
    .getOrElse(fail("no README.md here or above"))

  private val docs  = root.resolve("docs").resolve("src")
  // Every page as found.
  private val pages = scala.util.Using.resource(Files.list(docs))(_.iterator.asScala.map(_.getFileName.toString)
    .filter(_.endsWith(".md")).toVector.sorted)

  private def text(p: Path) = String(Files.readAllBytes(p), StandardCharsets.UTF_8)

  /** The targets of a Markdown text's links and images, `[text](target)` and `![alt](target)`. */
  private def targets(markdown: String): Vector[String] =
    """!?\[[^\]]*\]\(([^)\s]+)\)""".r.findAllMatchIn(markdown).map(_.group(1)).toVector

  "The documentation" should "have its pages" in {
    val missing = Vector("getting-started.md", "cheatsheet.md", "plant-model.md", "controller.md", "scenarios.md")
      .filterNot(p => Files.exists(docs.resolve(p)))
    assert(missing.isEmpty, missing)
  }

  it should "link and show only files that exist" in {
    val broken = for
      page   <- pages
      target <- targets(text(docs.resolve(page)))
      if !target.startsWith("http") && !target.startsWith("#")
      file = target.takeWhile(_ != '#')
      if !Files.exists(docs.resolve(file).normalize())
    yield s"$page -> $target"
    assert(broken.isEmpty, broken)
  }

  /** The anchors GitHub gives a Markdown text's headings: lower case, punctuation dropped, spaces as hyphens, a repeated
   *  heading numbered from `-1`; headings inside fenced code are not headings. */
  private def anchors(markdown: String): Set[String] =
    val (_, headings) = markdown.linesIterator.foldLeft((false, Vector.empty[String])) { case ((fenced, acc), line) =>
      if line.trim.startsWith("```") then (!fenced, acc)
      else if !fenced && line.startsWith("#") then (fenced, acc :+ line.dropWhile(_ == '#').trim)
      else (fenced, acc)
    }
    val slugs = headings.map(_.toLowerCase.replaceAll("""[^\p{L}\p{N} _-]""", "").replace(' ', '-'))
    slugs.zipWithIndex.map { (s, i) =>
      val before = slugs.take(i).count(_ == s)
      if before == 0 then s else s"$s-$before"
    }.toSet

  it should "link only to headings that exist, in the page itself or in another" in {
    val sources = pages.map(docs.resolve) :+ root.resolve("README.md")
    val broken = for
      source <- sources
      target <- targets(text(source))
      if !target.startsWith("http") && target.contains('#')
      (file, fragment) = target.splitAt(target.indexOf('#'))
      page = if file.isEmpty then source else source.getParent.resolve(file).normalize()
      if file.isEmpty || file.endsWith(".md")
      if !Files.exists(page) || !anchors(text(page)).contains(fragment.drop(1))
    yield s"${source.getFileName} -> $target"
    assert(broken.isEmpty, broken)
  }

  it should "be reached from the README" in {
    val readme = targets(text(root.resolve("README.md")))
    val unlinked = pages.filterNot(p => readme.exists(_.endsWith(s"docs/src/$p")))
    assert(unlinked.isEmpty, unlinked)
  }

  "The page on writing a scenario" should "give only examples that the PID's run accepts" in {
    val page    = text(docs.resolve("scenarios.md"))
    val whole   = """(?s)```json\n(.*?)```""".r.findAllMatchIn(page).map(_.group(1)).toVector
    val events  = """`(\{ "at".*?\})` \|""".r.findAllMatchIn(page).map(_.group(1)).toVector
    val context = app.Scenarios.shippedContexts.flatMap(_.toMap.get("pid").toRight("no PID")).fold(e => fail(e), identity)
    val refused = (whole ++ events.map(e => s"""{"format": 1, "name": "example", "events": [$e]}""")).flatMap(doc =>
      simulation.Scenario.load(doc, context).left.toOption.map(why => s"$doc: ${why.mkString("; ")}"))
    assert(whole.nonEmpty && events.sizeIs == 8 && refused.isEmpty, refused)
  }

  /** Every file under `dir` with one of the text formats a user receives, but `buildUi`'s copy of the page. */
  private def shipped(dir: String): Vector[Path] =
    scala.util.Using.resource(Files.walk(root.resolve(dir)))(_.iterator.asScala.toVector)
      .filterNot(_.iterator.asScala.exists(_.toString == "aiace-ui"))
      .filter(p => Vector(".md", ".json", ".svg", ".css", ".html").exists(p.getFileName.toString.endsWith))

  "What a user reads or a JAR carries" should "cite no entry of the working documents (D_0038)" in {
    val internal = """\b[A-Z]_\d{4}\b|\bAIACE [A-Z]\d+\b|METHODOLOGY|DesignNotes""".r
    val files = Vector("README.md", "CHANGELOG.md", "NOTICE", "LICENSE", "package.json").map(root.resolve) ++
      Vector("docs/src", "web/static", "shared/src/main", "controllers/src/main", "runtime/src/main", "demo/src/main").flatMap(shipped)
    val cited = for
      file      <- files
      (line, i) <- text(file).linesIterator.zipWithIndex
      id        <- internal.findFirstIn(line)
    yield s"${root.relativize(file)}:${i + 1} $id"
    assert(files.exists(_.endsWith("uf-test.json")) && cited.isEmpty, cited)
  }

  // Read across line ends, so that a citation wrapped in a comment is found too. The pattern does not match itself.
  "The sources, the build and the workflows" should "cite none of AIACE's working documents, in a comment or a test's name" in {
    val private_ = """\bAIACE[\s/*#']+(?:[A-Z]_\d{4}|[A-Z]\d+\b|DesignNotes|decision [A-Z]\d)""".r
    val sources  = Vector("shared", "controllers", "runtime", "demo", "web", "web-render", "guards").map(p => root.resolve(p).resolve("src"))
      .filter(Files.exists(_)).flatMap(d => scala.util.Using.resource(Files.walk(d))(_.iterator.asScala.toVector))
      .filter(_.getFileName.toString.endsWith(".scala"))
    val build    = Vector(root, root.resolve("project"), root.resolve(".github/workflows"), root.resolve("docs"))
      .flatMap(d => scala.util.Using.resource(Files.list(d))(_.iterator.asScala.toVector))
      .filter(p => Vector(".sbt", ".scala", ".yml", ".puml", ".gitignore").exists(p.getFileName.toString.endsWith))
    val cited    = for
      file <- sources ++ build
      m    <- private_.findFirstIn(text(file))
    yield s"${root.relativize(file)}: ${m.replaceAll("\\s+", " ")}"
    assert(sources.sizeIs > 100 && build.sizeIs > 5 && cited.isEmpty, cited)
  }
