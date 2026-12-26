// Versions as SIGMA and Leonardo (AIACE DesignNotes Q7), so the three builds share one proven plugin set.
addSbtPlugin("org.jetbrains.scala" % "sbt-ide-settings"         % "1.1.4")   // idePackagePrefix
addSbtPlugin("com.github.sbt"     % "sbt-dynver"               % "5.1.1")   // version from git tags
addSbtPlugin("org.scala-js"       % "sbt-scalajs"              % "1.22.0")
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")
addSbtPlugin("com.eed3si9n"       % "sbt-assembly"             % "2.5.0")   // the runnable JAR (AIACE D_0040), SIGMA's version

// The jsdom JS environment for the page's render tests (AIACE F_0045), SIGMA's version. From Maven Central; jsdom
// itself comes from npm (package.json) and is not needed to build AIACE - see `jsdomAvailable` in build.sbt.
libraryDependencies += "org.scala-js" %% "scalajs-env-jsdom-nodejs" % "1.1.1"

// Google's Jib library, which builds the container images inside sbt (AIACE F_0177, project/Images.scala): no sbt plugin
// of it is on Maven Central, and the library needs no Docker daemon.
libraryDependencies += "com.google.cloud.tools" % "jib-core" % "0.28.4"

// jib-core 0.28.4 pulls Jackson 2.21.1, Guava 33.4.8 and Commons Lang 3.14.0, each with advisories (OSV): Jackson's
// fixed on its 2.21 line by 2.21.7, Guava's by 33.7.2, Commons Lang's by 3.18.0. Build-time only - they read the
// registry's and the image's JSON, never a user's - but lifted to the fixed lines (AIACE D_0249). Drop them when a jib-core
// release carries these or later.
dependencyOverrides ++= Seq(
  "com.fasterxml.jackson.core"     % "jackson-core"            % "2.21.10",
  "com.fasterxml.jackson.core"     % "jackson-databind"        % "2.21.10",
  "com.fasterxml.jackson.datatype" % "jackson-datatype-jsr310" % "2.21.10",
  "com.google.guava"               % "guava"                   % "33.7.2-jre",
  "org.apache.commons"             % "commons-lang3"           % "3.18.0"
)
