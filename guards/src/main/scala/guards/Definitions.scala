package it.grypho.scala.aiace
package guards

import plantmodel.{EquationKind, PlantModelRegistry, PlantModels}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using


/** Every shipped plant model loads (AIACE F_0019, AIACE DesignNotes Q25): a document wrong in a way no compiler sees
 *  would otherwise fail only at run time, in front of an evaluator.
 *
 *  Each `*.json` under the plant models' resource directory is loaded through the real loader; its `id`
 *  must be its file name, its diagram must ship beside it, and [[plantmodel.PlantModels.ids]] must list
 *  exactly the files shipped - a document not listed would never be offered, a listed one missing would
 *  fail when chosen. Every plant model installed ([[plantmodel.PlantModelRegistry.installed]], AIACE F_0201) loads too,
 *  whichever provider offers it, and its diagram is found. The scenarios and the controllers' file load too.
 */
object Definitions:

  /** Where the plant model documents ship, from the repository root. */
  private val Directory: Path = Path.of("demo", "src", "main", "resources", "plantmodel")

  /** Where the scenarios ship (AIACE F_0027). */
  private val ScenarioDirectory: Path = Path.of("demo", "src", "main", "resources", "scenario")

  /** The resource directory the demonstration ships from (AIACE D_0205). */
  private[guards] val Open: Path = Path.of("demo", "src", "main", "resources")

  /** Where the controllers' configuration files ship (AIACE F_0166), under a resource directory. */
  private[guards] val ControllerDirectory: Path = Path.of("controller")

  /** The `*.json` files of a directory, sorted; none when it is missing. */
  private[guards] def json(dir: Path): Vector[Path] =
    if !Files.isDirectory(dir) then Vector.empty
    else Using.resource(Files.list(dir))(_.iterator.asScala.filter(_.toString.endsWith(".json")).toVector.sorted)

  /** Each shipped scenario loads against `uf-test` with every controller kind installed (AIACE F_0111) - and
   *  `app.Scenarios.ids` lists exactly the files: a scenario naming a variable or
   *  parameter a pair lacks would otherwise be refused only when a user plays it. */
  private[guards] def scenarios(root: Path): Vector[String] =
    val files = json(root.resolve(ScenarioDirectory))
    val stems = files.map(_.getFileName.toString.stripSuffix(".json"))
    val loading = app.Scenarios.shippedContexts match
      case Left(why) => Vector(s"scenarios: no context to load them against - $why")
      case Right(contexts) =>
        for
          (id, context) <- contexts
          (file, stem)  <- files.zip(stems)
          fs            <- simulation.Scenario.load(Files.readString(file), context).left.toOption.toVector
        yield s"scenario $stem.json with the $id: ${fs.mkString("; ")}"
    loading ++
      stems.filterNot(app.Scenarios.ids.contains).map(s => s"scenario $s.json is shipped but not listed in Scenarios.ids") ++
      app.Scenarios.ids.filterNot(stems.contains).map(s => s"scenario $s is listed in Scenarios.ids but $s.json is not shipped")

  /** Each controllers' file shipped under `resources` configures its kinds with the kinds installed (AIACE F_0166): a file
   *  wrong in a way no compiler sees would otherwise stop the application when it starts.
   *
   *  @param root      the repository root
   *  @param resources the resource directory, from the root
   */
  private[guards] def controllers(root: Path, resources: Path): Vector[String] =
    json(root.resolve(resources).resolve(ControllerDirectory)).flatMap { file =>
      app.Controllers.read(Files.readString(file)).left.toOption.toVector
        .map(fs => s"controller ${file.getFileName}: ${fs.map(_.message).mkString("; ")}")
    }

  /** The open controllers' file, `app.Controllers.File`, is shipped and configures its kinds. */
  private def controllers(root: Path): Vector[String] =
    val named = app.Controllers.File.stripPrefix("/controller/")
    controllers(root, Open) ++
      Option.unless(Files.isRegularFile(root.resolve(Open).resolve(ControllerDirectory).resolve(named)))(s"controller $named is not shipped")

  /** The verdict on a repository's shipped plant models.
   *
   *  @param root the repository root
   *  @return the success line, or the report
   */
  def check(root: Path): Either[String, String] =
    val dir   = root.resolve(Directory)
    val files =
      if !Files.isDirectory(dir) then Vector.empty
      else Using.resource(Files.list(dir))(_.iterator.asScala.filter(_.toString.endsWith(".json")).toVector.sorted)
    val stems = files.map(_.getFileName.toString.stripSuffix(".json"))
    val loading = files.zip(stems).flatMap { (file, stem) =>
      EquationKind.load(Files.readString(file)) match
        case Left(failures) => Vector(s"$stem.json: ${failures.mkString("; ")}")
        case Right(kind) =>
          Option.when(kind.id != stem)(s"$stem.json: its id is '${kind.id}', not its file name").toVector ++
            kind.diagram.filterNot(d => Files.isRegularFile(dir.resolve(d))).map(d => s"$stem.json: no diagram $d beside it")
    }
    val registry =
      stems.filterNot(PlantModels.ids.contains).map(s => s"$s.json is shipped but not listed in PlantModels.ids") ++
        PlantModels.ids.filterNot(stems.contains).map(s => s"$s is listed in PlantModels.ids but $s.json is not shipped")
    val installed = PlantModelRegistry.installed
    val offered = installed.ids.flatMap { id =>
      installed.load(id).fold(fs => Vector(s"installed plant model $id: ${fs.mkString("; ")}"),
        kind => kind.diagram.filter(installed.diagram(id, _).isEmpty).map(d => s"installed plant model $id: no diagram $d").toVector)
    }
    val problems = Option.when(files.isEmpty)(s"no plant model document under $Directory").toVector ++ loading ++ registry ++ offered ++
      scenarios(root) ++ controllers(root)
    if problems.nonEmpty then Left(s"checkDefinitions: ${problems.size} problem(s):\n  " + problems.mkString("\n  "))
    else Right(s"checkDefinitions: ${files.size} plant model(s) load and match PlantModels.ids (${stems.mkString(", ")}); " +
               s"${app.Scenarios.ids.size} scenario(s) load against uf-test with ${app.Controllers.kinds.keys.toVector.sorted.mkString(" and ")}, " +
               "the open controllers' file configures them")
