// Versions as SIGMA and Leonardo, so the three builds share one proven plugin set.
addSbtPlugin("org.jetbrains.scala" % "sbt-ide-settings"         % "1.1.4")   // idePackagePrefix
addSbtPlugin("com.github.sbt"     % "sbt-dynver"               % "5.2.0")   // version from git tags, Leonardo's
// Publishing to Maven Central (D_0043), as Leonardo publishes: one plugin, which brings sbt-dynver and sbt-pgp and reads its
// whole configuration from four environment variables (release.yml), so no credential is ever written here. Since 1.11
// it uploads through sbt's own Central Portal support, so no `sonatype*` key exists in this build.
addSbtPlugin("com.github.sbt"     % "sbt-ci-release"           % "1.12.1")
addSbtPlugin("org.scala-js"       % "sbt-scalajs"              % "1.22.0")
addSbtPlugin("org.portable-scala" % "sbt-scalajs-crossproject" % "1.4.0")
addSbtPlugin("com.eed3si9n"       % "sbt-assembly"             % "2.5.0")   // the runnable JAR, SIGMA's version
addSbtPlugin("com.typesafe"       % "sbt-mima-plugin"          % "1.2.1")   // binary compatibility within 1.x, Leonardo's and SIGMA's

// The jsdom JS environment for the page's render tests, SIGMA's version. From Maven Central; jsdom
// itself comes from npm (package.json) and is not needed to build AIACE - see `jsdomAvailable` in build.sbt.
libraryDependencies += "org.scala-js" %% "scalajs-env-jsdom-nodejs" % "1.1.1"

// Google's Jib library, which builds the container images inside sbt (project/Images.scala): no sbt plugin
// of it is on Maven Central, and the library needs no Docker daemon.
libraryDependencies += "com.google.cloud.tools" % "jib-core" % "0.28.4"

// jib-core 0.28.4 pulls Jackson 2.21.1, Guava 33.4.8 and Commons Lang 3.14.0, each with advisories (OSV): Jackson's
// fixed on its 2.21 line by 2.21.7, Guava's by 33.7.2, Commons Lang's by 3.18.0. Build-time only - they read the
// registry's and the image's JSON, never a user's - but lifted to the fixed lines. Drop them when a jib-core
// release carries these or later.
dependencyOverrides ++= Seq(
  "com.fasterxml.jackson.core"     % "jackson-core"            % "2.21.10",
  "com.fasterxml.jackson.core"     % "jackson-databind"        % "2.21.10",
  "com.fasterxml.jackson.datatype" % "jackson-datatype-jsr310" % "2.21.10",
  "com.google.guava"               % "guava"                   % "33.7.2-jre",
  "org.apache.commons"             % "commons-lang3"           % "3.18.0",
  // sbt-pgp 2.3.2 (from sbt-ci-release 1.12.1) resolves BouncyCastle 1.78.1, which carries advisories; 1.87 has none.
  // Build-time only, in release.yml's publish job. Drop it once sbt-pgp depends on BC 1.84 or later.
  "org.bouncycastle"               % "bcpg-jdk18on"            % "1.87",
  "org.bouncycastle"               % "bcprov-jdk18on"          % "1.87"
)
