package it.grypho.scala.aiace
package guards

import java.nio.file.Path

import Sources.{SourceFile, Violation}

/** The library seam of AIACE DesignNotes Q8 as a check that fails: what the controllers, the contract and the
 *  plant models may reach.
 *
 *  A controller may reach only the contract, its own packages, the expression helper, Leonardo, ujson and the
 *  standard library, so that the controllers can later leave as a library; the contract, which would leave with
 *  them, the same less the controllers and the helper plus upickle (its codecs); the expression helper, which
 *  would leave too, Leonardo and the standard library only (AIACE F_0033, AIACE Q50: a controller's structural hypothesis and
 *  the plant models parse Leonardo expressions alike); a plant model anything but a controller (AIACE O4: the controller never sees the
 *  plant model, and the plant model never drives a controller).
 *
 *  Textual, on [[Sources.codeOnly]] (AIACE DesignNotes Q33). Each file's package comes from its package clauses;
 *  what a name means comes from the packages and top-level definitions the sources declare, resolved
 *  innermost scope first as the compiler does. Checked: every `import` and `export`, selector lists
 *  included, and every qualified name in code (`plantmodel.UfTest.load()`, `java.sql.DriverManager`), and a
 *  bare name of a definition the file can see without an import (the root package's `ServerMain`).
 */
object ImportSeam:

  /** A package whose reach is limited.
   *
   *  @param pkg     the package, its subpackages included
   *  @param reason  what the rule is and why, for the report
   *  @param permits whether a fully qualified name may be reached from it
   */
  final case class Seam(pkg: String, reason: String, permits: String => Boolean)

  private val Root     = "it.grypho.scala.aiace"
  private val Leonardo = "it.grypho.scala.leonardo"
  // "The standard library" (AIACE Q19, AIACE Q30), read as Scala's and the JDK's java.lang / java.util: the parts that
  // compute. java.io, java.nio, java.net, java.sql are the server's and the database's (AIACE Q33).
  private val StandardLibrary = Vector("scala", "java.lang", "java.util")

  private def within(name: String, prefix: String) = name == prefix || name.startsWith(prefix + ".")
  private def only(prefixes: Vector[String]): String => Boolean = name => prefixes.exists(within(name, _))

  /** The seams, each with its rule. */
  val Seams: Vector[Seam] = Vector(
    Seam(s"$Root.controller",
         "a controller reaches only the contract, its own packages, the expression helper, Leonardo, ujson and the standard library (AIACE Q8, AIACE Q50)",
         only(Vector(s"$Root.contract", s"$Root.controller", s"$Root.expression", Leonardo, "ujson") ++ StandardLibrary)),
    Seam(s"$Root.expression",
         "the expression helper reaches only itself, Leonardo and the standard library: it leaves with the controllers (AIACE Q50)",
         only(Vector(s"$Root.expression", Leonardo) ++ StandardLibrary)),
    Seam(s"$Root.contract",
         "the contract reaches only itself, Leonardo, ujson / upickle and the standard library: it leaves with the controllers (AIACE Q8)",
         only(Vector(s"$Root.contract", Leonardo, "ujson", "upickle") ++ StandardLibrary)),
    Seam(s"$Root.plantmodel",
         "a plant model never reaches a controller (AIACE O4)",
         name => !within(name, s"$Root.controller"))
  )

  // The top-level names of the libraries a source can name. A qualified name starting with one is checked
  // wherever it appears; any other unresolved name inside a body (`import v.*`) is taken for a local value.
  private val LibraryRoots =
    Set("java", "javax", "jdk", "sun", "com", "org", "net", "io", "scala", "ujson", "upickle", "geny", "cats", "algebra", "spire")

  private val PackageClause = """^package\s+([\w.]+)\s*:?\s*$""".r
  private val TopLevelDef   =
    """^(?:(?:final|sealed|abstract|case|private|protected|open|transparent|inline|implicit|lazy|opaque|infix)\s+)*(?:object|class|trait|enum|def|val|var|type|given)\s+([A-Za-z_]\w*)""".r
  private val ImportLine    = """^(\s*)(?:import|export)\s+(.+)$""".r
  private val QualifiedName = """(?<![\w.$])[A-Za-z_]\w*(?:\s*\.\s*[A-Za-z_]\w*)*""".r

  /** One source, parsed as far as the seam needs.
   *
   *  @param file   the source
   *  @param code   its lines, code only
   *  @param scopes the packages its clauses open, outermost first (`a.b`, then `a.b.c` for `package a.b` +
   *                `package c`)
   */
  private[guards] final case class Parsed(file: SourceFile, code: Vector[String], scopes: Vector[String]):
    def pkg: String = scopes.lastOption.getOrElse("")
    def packageLines: Int = code.indexWhere(l => l.trim.nonEmpty && PackageClause.findFirstIn(l.trim).isEmpty) match
      case -1 => code.size
      case n  => n
    /** The fully qualified names of its top-level definitions. */
    def declared: Vector[String] =
      code.flatMap(l => TopLevelDef.findFirstMatchIn(l).map(m => if pkg.isEmpty then m.group(1) else s"$pkg.${m.group(1)}")).distinct

  private[guards] def parse(file: SourceFile): Parsed =
    val code    = Sources.codeOnly(file.text).split("\n", -1).toVector
    val clauses = code.iterator.map(_.trim).filter(_.nonEmpty)
      .takeWhile(l => PackageClause.findFirstIn(l).isDefined)
      .collect { case PackageClause(name) => name }
      .toVector
    Parsed(file, code, clauses.scanLeft("")((acc, c) => if acc.isEmpty then c else s"$acc.$c").drop(1))

  /** What the sources declare: every package (and its prefixes), and the top-level names of each. */
  private final case class Index(packages: Set[String], definitions: Map[String, Set[String]]):

    /** The fully qualified name a name's first segment stands for in a file, if the sources declare it.
     *
     *  @param first  the first segment
     *  @param scopes the file's scopes
     */
    def resolve(first: String, scopes: Vector[String]): Option[String] =
      scopes.reverseIterator.collectFirst {
        case s if packages(s"$s.$first") || definitions.get(s).exists(_(first)) => s"$s.$first"
      }

  private def index(parsed: Vector[Parsed]): Index =
    val packages = parsed.map(_.pkg).filter(_.nonEmpty).flatMap { p =>
      val parts = p.split('.')
      parts.indices.map(i => parts.take(i + 1).mkString("."))
    }.toSet
    val definitions = parsed.groupMapReduce(_.pkg)(p => p.code.flatMap(l => TopLevelDef.findFirstMatchIn(l).map(_.group(1))).toSet)(_ ++ _)
    Index(packages, definitions)

  /** The names an import or export clause reaches, as written: `a.b.{c, d as e, *}` reaches `a.b.c`,
   *  `a.b.d` and `a.b`; `a.b.*` reaches `a.b`.
   */
  private def importedNames(body: String): Vector[String] =
    splitTopLevel(body).flatMap { clause =>
      val c = clause.trim
      c.indexOf('{') match
        case -1 =>
          Vector(dropWildcard(c.replaceAll("""\s+as\s+\w+$""", "").replaceAll("\\s", "")))
        case open =>
          val prefix    = c.take(open).replaceAll("\\s", "").stripSuffix(".")
          val selectors = c.drop(open + 1).takeWhile(_ != '}').split(',').toVector.map(_.trim).filter(_.nonEmpty)
          selectors.map { s =>
            val name = s.split("""\s+as\s+|\s*=>\s*""").headOption.getOrElse(s).trim
            if name == "*" || name == "_" || name == "given" || name.startsWith("given ") then prefix
            else s"$prefix.$name"
          }.distinct
    }

  private def dropWildcard(name: String): String =
    Seq(".*", "._", ".given").find(name.endsWith).fold(name)(w => name.dropRight(w.length))

  private def splitTopLevel(body: String): Vector[String] =
    val (parts, last, _) = body.foldLeft((Vector.empty[String], "", 0)) { case ((done, cur, depth), ch) =>
      ch match
        case ',' if depth == 0 => (done :+ cur, "", depth)
        case '{'               => (done, cur + ch, depth + 1)
        case '}'               => (done, cur + ch, depth - 1)
        case _                 => (done, cur + ch, depth)
    }
    (parts :+ last).filter(_.trim.nonEmpty)

  /** The fully qualified name a written name reaches, or `None` when it is not one to judge (a local value).
   *
   *  @param written  the name, segments separated by dots
   *  @param scopes   the file's scopes
   *  @param inBody   whether it appears inside a body, where an unresolved first segment is a local value
   *  @param imported whether an import names it: then one segment is a name too (`import upickle.*`)
   */
  private def reached(index: Index, written: String, scopes: Vector[String], inBody: Boolean,
                      imported: Boolean): Option[String] =
    val segments = written.split('.').toVector.map(_.trim)
    segments match
      case "_root_" +: rest if rest.nonEmpty => Some(rest.mkString("."))
      case first +: rest =>
        index.resolve(first, scopes) match
          // A bare name in code that resolves to a package is a value or a parameter of that name (a field
          // `controller: Boolean`): a package cannot be used bare, so only a name through it reaches it.
          case Some(full) if rest.isEmpty && !imported && index.packages(full) => None
          case Some(full) => Some((full +: rest).mkString("."))
          case None =>
            val library = LibraryRoots(first) || (first == "it" && rest.headOption.contains("grypho"))
            Option.when((rest.nonEmpty || imported) && (library || !inBody))(segments.mkString("."))
      case _ => None

  /** Every violation of the seams in a set of sources.
   *
   *  @param files every main source of the repository: the names they declare are what resolves
   *  @return the violations, by file and line; one per name per line
   */
  def violations(files: Vector[SourceFile]): Vector[Violation] =
    reaches(files).flatMap { (p, i, names) =>
      Seams.find(s => within(p.pkg, s.pkg)).toVector.flatMap { seam =>
        names.filterNot(seam.permits).map { name =>
          Violation(p.file.relative, i + 1, s"reaches $name, but ${seam.reason}", p.file.text.split("\n", -1)(i))
        }
      }
    }

  /** What each line of a set of sources reaches, by the resolution above: one resolver for every guard that judges
   *  names (AIACE F_0202's `checkOpenSeam` too).
   *
   *  @param files the sources: the names they declare are what resolves
   *  @return each line past the package clauses that reaches a name, with the file, the line's index and the names
   */
  private[guards] def reaches(files: Vector[SourceFile]): Vector[(Parsed, Int, Vector[String])] =
    val parsed = files.map(parse)
    val idx    = index(parsed)
    parsed.flatMap { p =>
      p.code.indices.drop(p.packageLines).flatMap { i =>
        val line = p.code(i)
        val names = line match
          case ImportLine(indent, body) =>
            importedNames(body).flatMap(reached(idx, _, p.scopes, inBody = indent.nonEmpty, imported = true))
          case _ =>
            QualifiedName.findAllIn(line).toVector.flatMap(reached(idx, _, p.scopes, inBody = true, imported = false))
        Option.when(names.nonEmpty)((p, i, names.distinct))
      }
    }

  /** Every violation of the seams in a repository's main sources.
   *
   *  @param root the repository root
   *  @return the violations, by file and line
   */
  def scan(root: Path): Vector[Violation] =
    violations(Sources.mainSources(root))

  /** How many main source files of a repository lie under a seam, for the success line.
   *
   *  @param files the sources
   */
  def guarded(files: Vector[SourceFile]): Int =
    files.map(parse).count(p => Seams.exists(s => within(p.pkg, s.pkg)))
