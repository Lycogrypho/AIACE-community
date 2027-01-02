import com.typesafe.tools.mima.core.{Problem, ProblemFilters}
import com.typesafe.tools.mima.plugin.MimaPlugin
import org.scalajs.jsenv.jsdomnodejs.JSDOMNodeJSEnv

import scala.sys.process.{Process, ProcessLogger}

// AIACE Community's build: Scala 3.9 LTS, sbt 1.13.0, JDK 25. Libraries and conventions follow SIGMA.

ThisBuild / organization     := "it.grypho"
ThisBuild / organizationName := "Grypho"
ThisBuild / homepage             := Some(url("https://github.com/Lycogrypho/AIACE-community"))
ThisBuild / scmInfo              := Some(ScmInfo(url("https://github.com/Lycogrypho/AIACE-community"),
                                      "scm:git:https://github.com/Lycogrypho/AIACE-community.git",
                                      Some("scm:git:git@github.com:Lycogrypho/AIACE-community.git")))
// Maven Central refuses an artifact without a name, a description, a URL, licences, SCM or developers (D_0043, as
// Leonardo's build): the descriptions are each project's, the licences `openLicence`'s.
ThisBuild / developers           := List(Developer("Lycogrypho", "Cosimo Attanasi", "c.attanasi@grypho.it",
                                                   url("https://github.com/Lycogrypho")))
// Within 1.x a minor release keeps binary compatibility: it reaches the POM, so a consumer's build can tell.
ThisBuild / versionScheme        := Some("early-semver")
// Published to the Central Portal, where `it.grypho` is verified, by sbt-ci-release (project/plugins.sbt) through sbt's
// own Central support, and nothing here sets the host: the retired sbt-sonatype plugin's `sonatypeCredentialHost` line
// would stop the build loading (Leonardo's build.sbt). The version is sbt-dynver's, from the tag release.yml runs on.
// Release tags are bare, `1.0.0` (D_0048): by default sbt-dynver reads only `v*` tags and would ignore them.
ThisBuild / dynverVTagPrefix := false
// `licenses` is per project: `openLicence` below, never at ThisBuild.
// The newest 3.9 patch on 2026-11-10. A library built with 3.x is consumable only from 3.x and later,
// so this is also the floor of a future controller library's consumers - SIGMA is on 3.9.0.
ThisBuild / scalaVersion     := "3.9.0"

ThisBuild / scalacOptions ++= Seq(
  "-encoding", "UTF-8",
  "-feature",
  "-deprecation",
  "-unchecked",
  "-Werror"
)

ThisBuild / Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-oD")

// The JDK floor is Leonardo's: its next release is compiled for Java 25, so AIACE cannot run on
// less. Emitted with -release on the JVM projects, so the class files say so; BuildSpec pins major 69.
lazy val JdkFloor        = 25
lazy val jdkFloorOptions = Seq("-release", JdkFloor.toString)
// The oldest Java update an image may carry: it ships this machine's, and whoever runs it does not update it. Raise it
// with Java's quarterly security updates.
lazy val ImageRuntimeFloor = "25.0.5"

// A Leonardo release from Maven Central, 3.9.1 (2026-12-10). A dynamic revision (latest.integration) was
// rejected: the build would change without a commit, and a run could not be reproduced.
lazy val LeonardoVersion  = "3.9.1"
lazy val ScalaTestVersion = "3.2.20"
// SIGMA's version and the newest release on 2026-11-10. Its ujson.Value types the contract's
// opaque snapshots and event details.
lazy val UpickleVersion   = "4.4.3"
// SIGMA's front-end libraries, the newest releases on 2026-11-11.
lazy val LaminarVersion   = "17.2.1"
lazy val DomVersion       = "2.8.1"
// The two database engines a user chooses between at start-up; the newest
// releases on 2026-11-11. Both ship in the JAR.
lazy val SqliteVersion    = "3.54.1.0"
lazy val H2Version        = "2.5.252"

// Only the IDE reads idePackagePrefix, so sbt's lintUnused would flag it on every load. Set build-wide
// too: the IDE synthesises a module for the cross-project's shared sources, which no project's setting
// reaches, and without the prefix it reads `package ...aiace.contract` in `contract/` as misplaced.
Global / excludeLintKeys += idePackagePrefix
ThisBuild / idePackagePrefix := Some("it.grypho.scala.aiace")

lazy val commonSettings = Seq(
  // Files under src/main/scala belong to it.grypho.scala.aiace without the matching directories.
  idePackagePrefix    := Some("it.grypho.scala.aiace"),
  libraryDependencies += "org.scalatest" %%% "scalatest" % ScalaTestVersion % Test
)

/** `names` in the repository root, into a JAR's `META-INF/` - the licence travels with it (as SIGMA's). */
def licenceFiles(root: File, names: String*): Seq[(File, String)] =
  names.map(root / _).filter(_.exists).map(f => f -> s"META-INF/${f.getName}")

/** The licence of AIACE's open projects: GPL-3.0-only, `LICENSE` and `COPYING` (the
 *  GPL's text) in each JAR. */
lazy val openLicence: Seq[Setting[_]] = Seq(
  licenses := Seq("GPL-3.0-only" -> url("https://www.gnu.org/licenses/gpl-3.0.txt")),
  Compile / packageBin / mappings ++= licenceFiles((LocalRootProject / baseDirectory).value, "LICENSE", "COPYING")
)

/** The release the published projects must stay binary compatible with: `versionScheme` promises it, `checkCompatibility`
 *  holds it. Raise it as the first commit after a release, once Maven Central serves that release: before that, the
 *  check asks for an artifact that does not exist. An intended break goes into `mimaBinaryIssueFilters` with its reason. */
lazy val mimaBaseline = "1.0.1"

/** A project's own artifact as released: `projectID` keeps the `_sjs1` of a Scala.js project. */
def released(current: ModuleID): ModuleID =
  current.withRevision(mimaBaseline).withExplicitArtifacts(Vector.empty).withExtraAttributes(Map.empty)

/** The project is compared with its last release. A published project without this fails `checkCompatibility`. For
 *  Scala.js, MiMa reads the class files its compiler writes beside the IR: the same signatures, not the JS types. */
lazy val compatible: Seq[Setting[_]] = Seq(mimaPreviousArtifacts := Set(released(projectID.value)))

/** The project's tests JAR published beside it (classifier `tests`), its licence inside, for the tests of a build on top
 *  of this one (D_0042). `checkTestsJars` names the helpers it must hold; `Test / mimaReportBinaryIssues` compares them
 *  with the last release's. */
lazy val testsJar: Seq[Setting[_]] = Seq(
  Test / publishArtifact := true,
  Test / packageBin / mappings ++= licenceFiles((LocalRootProject / baseDirectory).value, "LICENSE", "COPYING")
) ++ inConfig(Test)(MimaPlugin.projectSettings ++ Seq(
  // MiMa's own lookup ignores an artifact with a classifier, so the JAR is fetched here.
  mimaPreviousClassfiles := {
    val module = released(projectID.value).classifier("tests").intransitive()
    val jars   = dependencyResolution.value
      .retrieve(module, scalaModuleInfo.value, target.value / "mima-tests", streams.value.log)
      .fold(w => throw w.resolveException, _.filter(_.getName.endsWith("-tests.jar")))
    Map(module -> jars.headOption.getOrElse(sys.error(s"no tests JAR for $module")))
  },
  mimaCurrentClassfiles               := classDirectory.value,
  mimaFindBinaryIssues / fullClasspath := fullClasspath.value,
  // The JAR also holds the suites, which nobody builds on: only the helpers keep their signatures.
  mimaBinaryIssueFilters              := Seq(ProblemFilters.exclude[Problem]("*Spec*"))
))


/** Descriptors, values, protocol messages and their codecs: one definition for server and browser. */
lazy val shared = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("shared"))
  .settings(
    commonSettings,
    openLicence,
    compatible,
    name                := "aiace-shared",
    description         := "AIACE's descriptors, values, protocol messages and their codecs, for server and browser",
    libraryDependencies += "com.lihaoyi" %%% "upickle" % UpickleVersion
  )
  .jvmSettings(scalacOptions ++= jdkFloorOptions)

// The JVM side in projects: the controller library, what the servers share, the
// demonstration server. The import seam is a project boundary now: a controller cannot reach the server's
// packages because they are not on its classpath.

/** The controller library: the contract's server half, the controllers, the expression compiler. Leonardo,
 *  upickle / ujson (through `shared`) and the standard library only - no server, plant model, UI or database. */
lazy val controllers = project
  .in(file("controllers"))
  .dependsOn(shared.jvm)
  .settings(
    commonSettings,
    openLicence,
    compatible,
    name                := "aiace-controllers",
    description         := "AIACE's controller library: the controller contract, the multivariable PID, identification and autotuning",
    scalacOptions      ++= jdkFloorOptions,
    libraryDependencies += "it.grypho" %% "leonardo" % LeonardoVersion
  )


/** How the runnable JARs merge their dependencies' files, before sbt-assembly's own rules `old`. */
def jarMerge(old: String => sbtassembly.MergeStrategy): String => sbtassembly.MergeStrategy = {
  // Signing metadata of signed dependencies: invalid once their classes are repacked.
  case PathList("META-INF", xs @ _*) if xs.lastOption.exists(f =>
          f.endsWith(".SF") || f.endsWith(".DSA") || f.endsWith(".RSA") || f.endsWith(".EC") || f == "INDEX.LIST") =>
    MergeStrategy.discard
  // Multi-release overlays and module descriptors: the base classes are present, the classpath is flat.
  case PathList("META-INF", "versions", _*) => MergeStrategy.discard
  case "module-info.class"                   => MergeStrategy.discard
  // Service registrations (the JDBC drivers') must be merged, not overwritten.
  case PathList("META-INF", "services", _*) => MergeStrategy.concat
  // AIACE's own licence, the GPL's text and notice win over a dependency's file of the same name; NOTICE
  // carries theirs.
  case "LICENSE" | "LICENSE-APACHE" | "COPYING" | "NOTICE" => MergeStrategy.preferProject
  case x                                     => old(x)
}

/** What an AIACE server needs beside its domain: the wall clock, the HTTP hardening, the job queue and the JDBC
 *  plumbing. The JDK alone: the JDBC driver is the application's, and
 *  SQLite's here is for the tests. */
lazy val runtime = project
  .in(file("runtime"))
  .settings(
    commonSettings,
    openLicence,
    compatible,
    testsJar,
    name                := "aiace-runtime",
    description         := "What an AIACE server needs beside its domain: the clock, HTTP hardening, the job queue, JDBC plumbing",
    scalacOptions      ++= jdkFloorOptions,
    libraryDependencies ++= Seq(
      "org.xerial"  % "sqlite-jdbc" % SqliteVersion  % Test,
      // The images' tests read their configuration (ImageTar).
      "com.lihaoyi" %% "ujson"      % UpickleVersion % Test
    )
  )


// The container images' tasks: the image's digest, after it is written or pushed.
lazy val imageTar    = taskKey[String]("Build the project's container image for linux/amd64 into a tar under target/")
lazy val imagePush   = taskKey[String]("Push the project's container image to GHCR for linux/amd64 and arm64")
lazy val imageApp    = taskKey[Seq[java.nio.file.Path]]("The application's own JARs in its image")
lazy val imageLibs   = taskKey[Seq[java.nio.file.Path]]("Its dependencies' JARs in its image")
lazy val imageLabels = taskKey[Map[String, String]]("Its image's labels beside the title and the source: the version, the description, the licence")

/** A project's container image: `imageTar` writes `target/<name>-image.tar` for this machine's tests,
 *  `imagePush` pushes it to GHCR for amd64 and arm64 - in CI, where the packages stay private. `imageApp`, the
 *  application's own JARs, is the project's to set. */
def imageSettings(spec: Images.Spec, description: String): Seq[Setting[_]] = Seq(
  imageTar    := Images.build(spec, imageApp.value, imageLibs.value, imageLabels.value, Images.Local,
                              Images.tar(spec, (target.value / s"${name.value}-image.tar").toPath)),
  imagePush   := {
    // The inputs outside the lambda: sbt evaluates a task's inputs before its body, wherever they are written.
    val (app, libs, labels) = (imageApp.value, imageLibs.value, imageLabels.value)
    Images.registry(spec, version.value, sys.env).fold(sys.error(_), to =>
      Images.build(spec, app, libs, labels, Images.Platforms, to))
  },
  imageLibs   := (Runtime / externalDependencyClasspath).value.files.map(_.toPath),
  imageLabels := Map("org.opencontainers.image.version" -> version.value,
                     // The project's own licence.
                     "org.opencontainers.image.licenses" -> licenses.value.map(_._1).mkString(" AND "),
                     "org.opencontainers.image.description" -> description)
)


/** The demonstration's image: the server on every interface of the container (the host publishes the port on its own
 *  loopback), trusting the peers its forwarding brings, its recordings in `/data`, a volume if the user
 *  mounts one. */
lazy val demoImageSpec = Images.Spec(
  name = "ghcr.io/lycogrypho/aiace", title = "AIACE-demo", mainClass = "it.grypho.scala.aiace.ServerMain",
  args = Seq("--listen", "any", "--trusted-network", "--no-browser", "--db-file", "/data/aiace.sqlite"), ports = Seq(8080),
  env = Map.empty, data = Some("/data"))

/** The demonstration server: plant models, simulation loop, noise, persistence, HTTP and the page. */
lazy val demo = project
  .in(file("demo"))
  .dependsOn(controllers, runtime % "compile->compile;test->test")
  .settings(
    commonSettings,
    openLicence,
    compatible,
    testsJar,
    name                := "aiace-demo",
    description         := "AIACE's demonstration server: a simulated plant model and its PID controller, in a browser",
    scalacOptions      ++= jdkFloorOptions,
    libraryDependencies ++= Seq(
      "org.xerial"       % "sqlite-jdbc" % SqliteVersion,
      "com.h2database"   % "h2"          % H2Version
    ),
    Compile / mainClass := Some("it.grypho.scala.aiace.ServerMain"),
    // AIACE's licence, the GPL's text and the notice travel inside every JAR of the demonstration, the runnable one
    // above all.
    Compile / resourceGenerators += Def.task {
      val home = (LocalRootProject / baseDirectory).value
      val dir  = (Compile / resourceManaged).value
      // The source's time kept: a fresh time on every build made the classes look newer than the JAR just built,
      // and AssemblySpec cancel itself as stale.
      Seq("LICENSE", "COPYING", "LICENSE-APACHE", "NOTICE").map { n => IO.copyFile(home / n, dir / n, preserveLastModified = true); dir / n }
    }.taskValue,
    checkPageJar := {
      val zip     = new java.util.zip.ZipFile((Compile / packageBin).value)
      val entries = try zip.stream.toArray.map(_.toString).toSet finally zip.close()
      val missing = Seq("index.html", "aiace.css", "main.js", "plotly.min.js").map("aiace-ui/" + _).filterNot(entries)
      if (missing.nonEmpty)
        sys.error(missing.mkString("checkPageJar: aiace-demo's JAR lacks ", ", ", " - run `sbt buildUi` first, in the same sbt or before it"))
      streams.value.log.success("checkPageJar: aiace-demo's JAR holds the page")
    },
    // Every way of publishing asks for the packaged artifacts, so none can publish a server without its page.
    packagedArtifacts := packagedArtifacts.dependsOn(checkPageJar).value,
    // The demonstration's runnable JAR: `sbt dist` (buildUi, then this) is the ordered path -
    // dependsOn runs buildUi first but does not order it before the resources copy that assembly reads (SIGMA's
    // lesson).
    assembly := assembly.dependsOn(LocalRootProject / buildUi).value,
    assembly / mainClass          := Some("it.grypho.scala.aiace.ServerMain"),
    assembly / assemblyJarName    := "aiace.jar",
    // `java -jar` honours this since JDK 22: sqlite-jdbc loads its native library, which JDK 25 warns about
    // without it. The sun.misc.Unsafe warning has no manifest attribute: the image's launcher
    // passes its flag, a plain `java -jar` shows it.
    assembly / packageOptions += Package.ManifestAttributes("Enable-Native-Access" -> "ALL-UNNAMED"),
    // Outside the Scala-versioned crossTarget, so that no Scala upgrade moves it.
    assembly / assemblyOutputPath := target.value / (assembly / assemblyJarName).value,
    assembly / assemblyMergeStrategy := jarMerge((assembly / assemblyMergeStrategy).value),
    // The open demonstration's container image, target/aiace-demo-image.tar.
    imageSettings(demoImageSpec, "AIACE's demonstration: a simulated plant model and its PID controller, in a browser"),
    imageApp := Seq((Compile / packageBin).value, (controllers / Compile / packageBin).value,
                    (runtime / Compile / packageBin).value, (shared.jvm / Compile / packageBin).value).map(_.toPath)
  )


/** The Scala.js thin client. It renders and sends commands; it never computes the simulation. */
lazy val web = project
  .in(file("web"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(shared.js)
  .settings(
    commonSettings,
    openLicence,
    compatible,
    name                            := "aiace-web",
    description                     := "AIACE's browser client: renders a run and sends commands, never computing the simulation",
    scalaJSUseMainModuleInitializer := true,
    libraryDependencies ++= Seq(
      "com.raquo"    %%% "laminar"     % LaminarVersion,
      "org.scala-js" %%% "scalajs-dom" % DomVersion
    )
  )

// The page's render tests: Laminar builds real DOM nodes, so they need a DOM - jsdom, from `npm install` at
// the repository root, driven by scalajs-env-jsdom-nodejs, as SIGMA's. A project of their own, outside the root
// aggregate: `web`'s pure suites keep running on plain Node inside `sbt test`, and no npm toolchain is ever needed
// to build or to run `sbt test`. `sbt uiTest` runs them, and says how to install jsdom when it is missing.
lazy val jsdomAvailable = settingKey[Boolean]("True when node_modules/jsdom is installed (required by uiTest)")
lazy val uiTest         = taskKey[Unit]("Run the page's render tests in jsdom (requires `npm install` at the repo root)")

lazy val webRender = project
  .in(file("web-render"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(web % "compile->compile;test->test")
  .settings(
    commonSettings,
    openLicence,
    name           := "aiace-web-render",
    publish / skip := true,
    jsdomAvailable := ((LocalRootProject / baseDirectory).value / "node_modules" / "jsdom" / "package.json").exists,
    // The stock Node environment without jsdom, so loading the build or listing tests never fails for want of it.
    jsEnv := (if (jsdomAvailable.value) new JSDOMNodeJSEnv() else new org.scalajs.jsenv.nodejs.NodeJSEnv())
  )


// `sbt buildUi` links the browser client (fullLinkJS, optimised) and copies it, the page, its stylesheet and
// the vendored Plotly into the demonstration's classpath resources under aiace-ui/, which it serves at `/`
// and `/aiace-ui/*` - so `sbt demo/run` and the JAR need no npm or runtime step. The
// copy is git-ignored, as SIGMA's bundle: it is a build output.
lazy val buildUi = taskKey[File]("Link the browser client and copy it, its page and Plotly into the demo's resources")
lazy val makeImage = taskKey[File]("Link a Java runtime for aiace.jar and package both as one folder and zip; after dist")

// Repository guards: compiled, tested checks of rules that can otherwise be
// broken without anything failing. Tooling, not product, so outside the root aggregate - `sbt test` keeps
// meaning the application's suites - and never published. As SIGMA's:
//   - run forked: a guard answers with its exit code, and sys.exit inside sbt's own JVM would end the
//     session, so the first guard of `checks` would stop the rest, reported as success;
//   - run from the repository root, since the guards take repository-relative paths;
//   - one main with subcommands, not a @main per guard (class files differing only in case collide on a
//     case-insensitive filesystem).
lazy val guards = project
  .in(file("guards"))
  // checkDefinitions loads the shipped plant models, scenarios and the controllers' file through the real loaders,
  // on the demonstration alone.
  .dependsOn(demo)
  .settings(
    commonSettings,
    name                          := "aiace-guards",
    scalacOptions                ++= jdkFloorOptions,
    publish / skip                := true,
    Compile / run / fork          := true,
    Compile / run / baseDirectory := (LocalRootProject / baseDirectory).value,
    // Scala 3.9's LazyVals calls sun.misc.Unsafe, and JDK 25 warns on stderr, which sbt relays from a
    // forked run as four [error] lines; harmless, and silenced so that a real error stands out.
    Compile / run / javaOptions   += "--sun-misc-unsafe-memory-access=allow",
    Compile / mainClass           := Some("it.grypho.scala.aiace.guards.Guards")
  )


lazy val checkSourceRules = taskKey[Unit]("Fail on what the source rules forbid (Option.get, null, == Some / None) in main sources, and on the environment inside a test's assert / assume")
lazy val checkImportSeam  = taskKey[Unit]("Fail when a controller, the contract or a plant model reaches past its seam")
lazy val checkScaladoc    = taskKey[Unit]("Fail on any Scaladoc warning; runs every project's doc first")
lazy val checkIdCounter   = taskKey[Unit]("Fail when CLAUDE.md's next free ID is not above every issued one (local only)")
lazy val checkDefinitions = taskKey[Unit]("Fail when a shipped plant model or scenario does not load, or is not the built-in list's")
lazy val checkTestsJars   = taskKey[Unit]("Fail when runtime's or demo's tests JAR is not published, or lacks a helper or the licence")
lazy val checkCompatibility = taskKey[Unit]("Fail when a published project, or a helper of its tests JAR, breaks binary compatibility with the last release")

// Not in `checks`: it needs the page linked, which only `dist`, the images and a release do.
lazy val checkPageJar     = taskKey[Unit]("Fail when aiace-demo's JAR lacks a file of the page; after buildUi, and before anything is published")

// Every published project: the aggregate's. One without `compatible` fails MiMa's check, never skips it.
lazy val publishedProjects = ScopeFilter(inAggregates(LocalRootProject, includeRoot = false))

// The projects checkScaladoc documents: the aggregate's and the guards'.
lazy val docProjects = ScopeFilter(inAggregates(LocalRootProject, includeRoot = false) || inProjects(guards))

lazy val root = project
  .in(file("."))
  .aggregate(shared.jvm, shared.js, controllers, runtime, demo, web)
  .settings(
    // Not "AIACE", the commercial product's name (D_0045): the IDE's root module and the Central Portal's deployment
    // (`sonaDeploymentName`) are named after it; the IDE's project name is `.idea/.name`. Nothing is published under it.
    name             := "aiace-community",
    publish / skip   := true,
    checkSourceRules := (guards / Compile / run).toTask(" source-rules").value,
    checkImportSeam  := (guards / Compile / run).toTask(" import-seam").value,
    // Scaladoc 3 ignores -Werror, so its warnings never fail `doc`. The guard reads each project's
    // persisted doc log, so every project's doc runs first, inside the task. And first its up-to-date cache
    // is deleted: a `doc` sbt finds up to date is skipped and leaves a log without the warnings, which made
    // the first version pass a broken link on a second run. Deleting the output does not help - the cache
    // ignores it and skips anyway (both measured).
    checkScaladoc := Def.sequential(
      Def.task(IO.delete(target.all(docProjects).value.map(_ / "streams" / "compile" / "doc" / "_global" / "streams" / "scala"))),
      Def.task { val _ = (Compile / doc).all(docProjects).value },
      (guards / Compile / run).toTask(" scaladoc")
    ).value,
    checkDefinitions := (guards / Compile / run).toTask(" definitions").value,
    // taskDyn: the render tests' task must not even be evaluated without jsdom.
    uiTest := Def.taskDyn {
      val log = streams.value.log
      if ((webRender / jsdomAvailable).value) Def.task((webRender / Test / test).value)
      else Def.task {
        log.warn("uiTest: jsdom is not installed, so the page's render tests cannot run.")
        log.warn("  Fix: run `npm install` in the repository root, then `sbt uiTest` again.")
        log.warn("  (AIACE itself does not need it: `sbt test` and the build are unaffected.)")
      }
    }.value,
    buildUi := {
      val log  = streams.value.log
      val js   = (web / Compile / fullLinkJSOutput).value / "main.js"
      val home = (web / baseDirectory).value
      val dest = (demo / Compile / resourceDirectory).value / "aiace-ui"
      // The sources' times kept: a second buildUi in one command (two JARs built) would otherwise make the resources
      // newer than the JAR the first one built, and AssemblySpec cancel it as stale.
      IO.copyFile(js, dest / "main.js", preserveLastModified = true)
      IO.copyDirectory(home / "static", dest, preserveLastModified = true)
      IO.copyFile(home / "vendor" / "plotly.min.js", dest / "plotly.min.js", preserveLastModified = true)
      log.success(s"buildUi: the browser client is in $dest")
      dest
    },
    // The self-contained image: `sbt distImage` = dist, then this. The JDK's own tools - those of the JVM
    // running sbt, the build's JDK 25, never the `java` on PATH - find the JAR's modules (jdeps, so the list follows
    // the dependencies), link them into a runtime (jlink; this JDK has no jmods and links from its own image, JEP
    // 493) and wrap runtime and JAR with a native launcher (jpackage app-image). An image runs only on the OS it
    // was linked on: this builds the host's.
    makeImage := {
      val log = streams.value.log
      val jar = (demo / assembly / assemblyOutputPath).value
      if (!jar.exists) sys.error(s"makeImage: $jar not found - run `sbt distImage`, or `sbt dist` first")
      // The runtime linked below is that of the JVM running sbt.
      val carried = java.lang.Runtime.version()
      if (carried.compareTo(java.lang.Runtime.Version.parse(ImageRuntimeFloor)) < 0)
        sys.error(s"makeImage: the image would carry Java $carried, older than $ImageRuntimeFloor: run sbt on an updated JDK")
      log.info(s"makeImage: the image carries Java $carried")
      val windows = scala.util.Properties.isWin
      val mac     = scala.util.Properties.isMac
      def tool(n: String) = (file(sys.props("java.home")) / "bin" / (if (windows) s"$n.exe" else n)).getAbsolutePath
      // The tool's own output on a failure: `!!` showed only "Nonzero exit value: 1", which cost a diagnosis.
      def run(cmd: Seq[String]): String = {
        val out  = new StringBuilder
        val code = Process(cmd).!(ProcessLogger(l => out.append(l).append('\n'), l => out.append(l).append('\n')))
        if (code != 0) sys.error(s"makeImage: ${file(cmd.head).getName} failed with exit code $code:\n${out.toString.trim}")
        out.toString.trim
      }
      val out     = (demo / target).value / "image"
      val input   = out / "input"
      val runtime = out / "runtime"
      // jpackage leaves the launcher read-only, and on Windows IO.delete silently keeps a read-only file and its
      // folders - jlink then refuses the existing output (measured on the second build).
      if (out.exists) (out ** "*").get().foreach(_.setWritable(true))
      IO.delete(out)
      if (out.exists) sys.error(s"makeImage: cannot delete $out - is AIACE running from it?")
      IO.copyFile(jar, input / jar.getName)
      val modules = run(Seq(tool("jdeps"), "--ignore-missing-deps", "--multi-release", JdkFloor.toString,
                            "--print-module-deps", jar.getAbsolutePath))
      log.info(s"makeImage: modules $modules")
      run(Seq(tool("jlink"), "--add-modules", modules, "--strip-debug", "--no-header-files", "--no-man-pages",
              "--compress", "zip-6", "--output", runtime.getAbsolutePath))
      // jpackage takes 1-3 numeric components only: dynver's `0.0.0+12-...` becomes `0.0.0`.
      val appVersion = """^\d+(\.\d+){0,2}""".r.findFirstIn(version.value).getOrElse("0.0.0")
      run(Seq(tool("jpackage"), "--type", "app-image", "--name", "AIACE-demo", "--vendor", "Grypho",
              "--app-version", appVersion, "--input", input.getAbsolutePath, "--main-jar", jar.getName,
              "--main-class", "it.grypho.scala.aiace.ServerMain", "--runtime-image", runtime.getAbsolutePath,
              "--java-options", "--enable-native-access=ALL-UNNAMED",
              "--java-options", "--sun-misc-unsafe-memory-access=allow",
              // The heap cap: left to the JVM, the heap's default sizing kept a 730 MiB working set; the
              // live data is under 20 MiB, and 256 MiB leaves room for a recorded run's CSV, built in memory.
              "--java-options", "-Xmx256m",
              "--dest", out.getAbsolutePath) ++
          // A console launcher: the server prints its address and stops with Ctrl+C; a windowless one could only
          // be stopped from the task manager.
          (if (windows) Seq("--win-console") else Seq.empty))
      val app = out / (if (mac) "AIACE-demo.app" else "AIACE-demo")
      Seq("LICENSE", "COPYING", "LICENSE-APACHE", "NOTICE").foreach(n => IO.copyFile(baseDirectory.value / n, app / n))
      val os  = if (windows) "windows" else if (mac) "macos" else "linux"
      val zip = (demo / target).value / s"aiace-$os-${sys.props("os.arch")}.zip"
      IO.delete(zip)
      IO.zip(Path.allSubpaths(app).map { case (f, p) => f -> s"${app.getName}/$p" }, zip, None)
      log.success(s"makeImage: $app, zipped as $zip")
      zip
    },
    // Local only: it reads the untracked working documents (CLAUDE.md, ToDo.md, Done.md).
    checkIdCounter := (guards / Compile / run).toTask(" id-counter").value,
    checkCompatibility := {
      val projects = mimaReportBinaryIssues.all(publishedProjects).value.size
      val _ = ((runtime / Test / mimaReportBinaryIssues).value, (demo / Test / mimaReportBinaryIssues).value)
      streams.value.log.success(s"checkCompatibility: $projects published projects and 2 tests JARs are compatible with $mimaBaseline")
    },
    // What another build's tests compile against (D_0042), so a helper renamed or moved fails here, not there.
    checkTestsJars := {
      def faults(project: String, published: Seq[Artifact], jar: File, classes: Seq[String]): Seq[String] = {
        val zip     = new java.util.zip.ZipFile(jar)
        val entries = try zip.stream.toArray.map(_.toString).toSet finally zip.close()
        val needed  = classes.map(c => s"it/grypho/scala/aiace/$c.class") ++ Seq("META-INF/LICENSE", "META-INF/COPYING")
        (if (published.exists(_.classifier.contains("tests"))) Nil else Seq(s"$project's tests JAR is not published")) ++
          needed.filterNot(entries).map(n => s"$project's tests JAR lacks $n")
      }
      val found =
        faults("runtime", (runtime / artifacts).value, (runtime / Test / packageBin).value,
               Seq("runtime/Tar", "runtime/TarEntry", "runtime/ImageTar")) ++
        faults("demo", (demo / artifacts).value, (demo / Test / packageBin).value,
               Seq("Artifacts", "controller/configuration/EntryFixtures", "http/ServedApi", "http/SessionFixtures",
                   "simulation/BlockingPlant", "simulation/FakeClock", "simulation/FixedController",
                   "simulation/Fixtures", "simulation/RefusingPlant", "simulation/ThrowingPlant", "testkit/Rig"))
      if (found.nonEmpty) sys.error(found.mkString("checkTestsJars:\n  ", "\n  ", ""))
      streams.value.log.success("checkTestsJars: runtime's and demo's tests JARs are published, with their helpers and licence")
    }
  )

// Every tracked-sources guard after the guards' own tests: what CI will run, with one definition.
// checkIdCounter is not in it: CI has no working documents to read.
addCommandAlias("checks", "; guards/test; checkSourceRules; checkImportSeam; checkDefinitions; checkScaladoc; checkTestsJars; checkCompatibility")

// The demonstration's runnable JAR, demo/target/aiace.jar, with the page linked into it first.
addCommandAlias("dist", "; buildUi; demo/assembly")

// The demonstration's container image, its page linked into it first: a tar for this machine's tests, or GHCR.
addCommandAlias("demoImage", "; buildUi; demo/imageTar")
addCommandAlias("demoImagePush", "; buildUi; demo/imagePush")

// The JAR with its own Java runtime and a native launcher, for the host's OS.
addCommandAlias("distImage", "; dist; makeImage")
// Every suite: the aggregate's, then the page's render tests (which need `npm install`).
addCommandAlias("testAll", "; test; uiTest")
