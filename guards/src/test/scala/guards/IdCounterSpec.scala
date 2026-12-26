package it.grypho.scala.aiace
package guards

import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.Files
import java.util.Locale

class IdCounterSpec extends AnyFlatSpec:

  /** An example ID, `kind` and `number` in the working documents' form: built, so that no real entry is cited. */
  private def example(kind: Char, number: Int) = s"${kind}_" + "%04d".formatLocal(Locale.ROOT, number)

  private val (issuedFirst, citedOnly, request, doneFirst, withdrawn) =
    (example('F', 44), example('F', 298), example('L', 6), example('F', 18), example('L', 15))

  private def claude(next: String) = s"# CLAUDE.md\n\nNext free ID:\n**$next** (F_$next / D_$next; one shared counter)\n"
  private val todo = s"# ToDo\n\n### P2.1 - $issuedFirst - An example entry  (2026-11-10)\n\n" +
                     s"Another project's $citedOnly, cited.\n### P4.9 - $request - An example request\n"
  private val done = s"# Done\n\n## $doneFirst - An example done  (2026-11-10)\n\n## $withdrawn - Withdrawn\n\n### Decisions\n"

  "IdCounter.next" should "read the counter from CLAUDE.md" in {
    assert(IdCounter.next(claude("0045")).contains(45))
    assert(IdCounter.next("no counter here").isEmpty)
  }

  "IdCounter.issued" should "read the IDs of the headings only, never the IDs cited in prose" in {
    assert(IdCounter.issued(todo) == Vector(issuedFirst, request))
    assert(IdCounter.issued(done) == Vector(doneFirst, withdrawn))
  }

  // The METHODOLOGY 3 and 5 templates separate a heading's parts with an em dash; an en dash is read alike.
  private val (em, en) = ("\u2014", "\u2013")
  private val origin   = s"(AIACE ${example('F', 209)})"
  private val todoDash = s"# ToDo\n\n### P2.1 $em $issuedFirst $em An example entry  (2026-12-26)\n\n" +
                         s"### P4.1 $em $request $origin $em A handed-over entry\n"
  private val doneDash = s"# Done\n\n## $doneFirst $en An example done  (2026-12-26)\n\n## $withdrawn $em Withdrawn\n"

  it should "read headings whose parts are separated by an em or en dash, as the METHODOLOGY templates write them" in {
    assert(IdCounter.issued(todoDash) == Vector(issuedFirst, request))
    assert(IdCounter.issued(doneDash) == Vector(doneFirst, withdrawn))
  }

  it should "read the heading's own ID, never the origin it cites in parentheses" in {
    assert(IdCounter.issued(s"### P4.1 - $request $origin - A handed-over entry\n") == Vector(request))
  }

  "IdCounter.check" should "pass when the counter is above every issued ID" in {
    val root = TempTree("CLAUDE.md" -> claude("0045"), "ToDo.md" -> todo, "Done.md" -> done)
    assert(IdCounter.check(root).isRight)
  }

  it should "fail when an issued ID has reached the counter" in {
    val root = TempTree("CLAUDE.md" -> claude("0044"), "ToDo.md" -> todo, "Done.md" -> done)
    assert(IdCounter.check(root).left.exists(_.contains(issuedFirst)))
  }

  it should "fail when one ID heads two entries, e.g. done but not moved out of ToDo.md" in {
    val root = TempTree("CLAUDE.md" -> claude("0045"), "ToDo.md" -> todo, "Done.md" -> (done + s"## $issuedFirst - Again\n"))
    assert(IdCounter.check(root).left.exists(_.contains(issuedFirst)))
  }

  it should "fail on an ID heading two entries when the headings use dashes" in {
    val root = TempTree("CLAUDE.md" -> claude("0045"), "ToDo.md" -> todoDash, "Done.md" -> (doneDash + s"## $issuedFirst $em Again\n"))
    assert(IdCounter.check(root).left.exists(_.contains(issuedFirst)))
  }

  it should "fail, not pass, when a working document is missing" in {
    val root = TempTree("ToDo.md" -> todo, "Done.md" -> done)
    assert(IdCounter.check(root).left.exists(_.contains("CLAUDE.md")))
  }

  it should "pass on this repository, where the working documents exist" in {
    val root = TempTree.repository
    assume(Files.isRegularFile(root.resolve("CLAUDE.md")), "the working documents are local, not tracked")
    assert(IdCounter.check(root).isRight, IdCounter.check(root))
  }
