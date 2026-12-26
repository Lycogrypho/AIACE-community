import com.google.cloud.tools.jib.api.{Containerizer, Jib, RegistryImage, TarImage}
import com.google.cloud.tools.jib.api.buildplan.{AbsoluteUnixPath, FileEntriesLayer, FileEntry, FilePermissions, Platform, Port}

import java.nio.file.{Files, Path}
import scala.collection.JavaConverters._

/** The container images (AIACE F_0177, AIACE DesignNotes 13.9), built by Google's Jib library inside sbt: no Docker daemon, no
 *  Dockerfile. The application's own JARs and its dependencies' are separate files in separate layers - the LGPL ones
 *  among them stay replaceable - on Eclipse Temurin's Java 25 runtime.
 */
object Images {

  /** The base image, pinned by the digest of its multi-platform index (read 2026-12-14), so a build is repeatable;
   *  bumped by hand, as a library is. */
  val Base = "eclipse-temurin:25-jre@sha256:daac5882d913911e9e6a8636545b89fa774963a97a2f18f57825d288246ff15a"

  /** What the registry build is made for: edge boxes are often ARM64 (AIACE decision G4). */
  val Platforms: Seq[Platform] = Seq(new Platform("amd64", "linux"), new Platform("arm64", "linux"))

  /** The local build's platform: a tar holds one. */
  val Local: Seq[Platform] = Seq(new Platform("amd64", "linux"))

  /** The user the application runs as: no root in the container. */
  val User = "1000:1000"

  /** An image.
   *
   *  @param name      its repository, e.g. `ghcr.io/lycogrypho/aiace`
   *  @param title     its title label
   *  @param mainClass the class it runs
   *  @param args      the default arguments
   *  @param ports     the ports it listens on
   *  @param env       its environment
   *  @param data      a directory made in it, the user's own (where a volume is mounted), if any
   */
  final case class Spec(name: String, title: String, mainClass: String, args: Seq[String], ports: Seq[Int],
                        env: Map[String, String], data: Option[String])

  /** The JVM's options in every image: the warnings JDK 25 prints for the native libraries and Scala's LazyVals
   *  silenced, as the jpackage launcher's (AIACE D_0042). */
  val JavaOptions: Seq[String] = Seq("--enable-native-access=ALL-UNNAMED", "--sun-misc-unsafe-memory-access=allow")

  /** The image built and handed to `to`: its digest.
   *
   *  @param spec      the image
   *  @param app       the application's own JARs
   *  @param libs      its dependencies' JARs
   *  @param labels    labels beside the title and the source (the licence among them, AIACE D_0204)
   *  @param platforms what it is made for
   *  @param to        where it goes: a tar or a registry
   */
  def build(spec: Spec, app: Seq[Path], libs: Seq[Path], labels: Map[String, String], platforms: Seq[Platform],
            to: Containerizer): String = {
    val base = Jib.from(Base)
      .setPlatforms(platforms.toSet.asJava)
      .addLayer(libs.asJava, AbsoluteUnixPath.get("/app/libs"))
      .addLayer(app.asJava, AbsoluteUnixPath.get("/app/lib"))
      .setEntrypoint((Seq("java") ++ JavaOptions ++ Seq("-cp", "/app/lib/*:/app/libs/*", spec.mainClass)).asJava)
      .setProgramArguments(spec.args.asJava)
      .setExposedPorts(spec.ports.map(p => Port.tcp(p)).toSet.asJava)
      .setEnvironment(spec.env.asJava)
      .setUser(User)
      .setLabels((Map(
        "org.opencontainers.image.title"    -> spec.title,
        "org.opencontainers.image.source"   -> "https://github.com/Lycogrypho/AIACE-community") ++ labels).asJava)
    // The data directory made empty and the user's, so that a named volume mounted on it starts as theirs.
    val built = spec.data.fold(base) { dir =>
      val empty = Files.createTempDirectory("aiace-image-data")
      base.addFileEntriesLayer(FileEntriesLayer.builder().setName("data").addEntry(new FileEntry(empty,
        AbsoluteUnixPath.get(dir), FilePermissions.fromOctalString("700"), FileEntriesLayer.DEFAULT_MODIFICATION_TIME, User)).build())
    }
    built.containerize(to.setToolName("aiace-sbt")).getDigest.toString
  }

  /** A tar of the image for this machine's tests, never pushed.
   *
   *  @param spec the image
   *  @param tar  where it is written
   */
  def tar(spec: Spec, tar: Path): Containerizer = Containerizer.to(TarImage.at(tar).named(s"${spec.name}:local"))

  /** A tag Docker accepts made of a version: `0.0.0+12-abc` becomes `0.0.0-12-abc`. */
  def tag(version: String): String = version.replaceAll("[^A-Za-z0-9_.-]", "-").take(128)

  /** The registry, the credentials from the environment: `GHCR_USER` / `GHCR_TOKEN`, or in CI `GITHUB_ACTOR` /
   *  `GITHUB_TOKEN`. The image is tagged with the version, and `main`.
   *
   *  @param spec    the image
   *  @param version the version
   *  @param env     the environment
   *  @return where it goes, or why it cannot go
   */
  def registry(spec: Spec, version: String, env: Map[String, String]): Either[String, Containerizer] = {
    val user  = env.get("GHCR_USER").orElse(env.get("GITHUB_ACTOR")).filter(_.nonEmpty)
    val token = env.get("GHCR_TOKEN").orElse(env.get("GITHUB_TOKEN")).filter(_.nonEmpty)
    (user, token) match {
      case (Some(u), Some(t)) =>
        Right(Containerizer.to(RegistryImage.named(s"${spec.name}:${tag(version)}").addCredential(u, t)).withAdditionalTag("main"))
      case _ => Left("no registry credentials: set GHCR_USER and GHCR_TOKEN (in CI, GITHUB_ACTOR and GITHUB_TOKEN)")
    }
  }
}
