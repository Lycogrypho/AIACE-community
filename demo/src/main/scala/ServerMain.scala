package it.grypho.scala.aiace

import http.{Api, Session}
import persistence.{Engine, RunStore}

import java.nio.file.Path
import java.util.concurrent.CountDownLatch

/** The server's entry point: `java -jar aiace.jar` or `sbt "demo/run ..."`, with `[--port n] [--listen local|any]
 *  [--trusted-network] [--public-port n] [--db sqlite|h2] [--db-file path] [--no-browser]`. Opens a session on the
 *  first built-in plant model, opens the database runs are recorded into (SQLite `aiace.sqlite` in the working
 *  directory by default, AIACE Q22 / AIACE Q31) and the operator's scenario library in `scenarios/` beside it (AIACE F_0153), serves on
 *  loopback - on every interface with `--listen any`, for a container whose port the host publishes on its own
 *  loopback (AIACE F_0177) - prints the address, opens it in the default browser where the desktop allows (AIACE D_0040), and
 *  runs until stopped. The data answer only requests addressed to localhost on the server's port, or on
 *  `--public-port` (the host's side of a container's published port), and only from this machine unless
 *  `--trusted-network` says every peer that reaches the port may drive the run (AIACE F_0217): the container's, whose
 *  peers come through the host's forwarding.
 *  A database that cannot be opened is reported and the server runs without recording, rather than not at all;
 *  so is a browser that cannot be opened. `--port 0` takes a free port, and the address printed is the real one.
 */
object ServerMain:

  private def option(args: List[String], name: String): Option[String] =
    args.sliding(2).collectFirst { case List(`name`, v) => v }

  /** The loopback address, where the server listens by default (AIACE O1). */
  val Loopback = "127.0.0.1"

  /** Every interface: `--listen any`, inside a container. */
  val Everywhere = "0.0.0.0"

  /** The address to listen on: `--listen local` (the default) or `--listen any`.
   *
   *  @param args the command line
   *  @return the address, or why the option is refused
   */
  def listen(args: List[String]): Either[String, String] =
    option(args, "--listen") match
      case None | Some("local") => Right(Loopback)
      case Some("any")          => Right(Everywhere)
      case Some(other)          => Left(s"--listen $other: local or any")

  /** Whether every peer that reaches the port may drive the run: `--trusted-network` (AIACE F_0217).
   *
   *  @param args the command line
   */
  def trusted(args: List[String]): Boolean = args.contains("--trusted-network")

  /** The port the host publishes the server on, accepted in `Host` beside the bound one: `--public-port n`, 1..65535
   *  (AIACE F_0217).
   *
   *  @param args the command line
   *  @return the port, if given, or why the option is refused
   */
  def publicPort(args: List[String]): Either[String, Option[Int]] =
    option(args, "--public-port") match
      case None    => Right(None)
      case Some(p) => p.toIntOption.filter(n => n >= 1 && n <= 65535).map(Some(_)).toRight(s"--public-port $p: 1 to 65535")

  /** The address printed: `localhost` for every interface, which no browser opens.
   *
   *  @param url the server's address
   */
  def shown(url: String): String = url.replace(s"//$Everywhere:", "//localhost:")

  /** Opens `url` in the default browser, or says why not: a headless machine, or a desktop without a browser. */
  private def browse(url: String): Either[String, Unit] =
    import java.awt.Desktop
    if java.awt.GraphicsEnvironment.isHeadless || !Desktop.isDesktopSupported then Left("no desktop")
    else
      val desktop = Desktop.getDesktop
      if !desktop.isSupported(Desktop.Action.BROWSE) then Left("the desktop cannot open a browser")
      else scala.util.Try(desktop.browse(java.net.URI.create(url))).toEither.left.map(_.getMessage)

  /** Starts the server.
   *
   *  @param args `--port n`, `--listen local|any`, `--trusted-network`, `--public-port n`, `--db sqlite|h2`,
   *              `--db-file path`, `--no-browser`
   */
  def main(args: Array[String]): Unit =
    val list   = args.toList
    val (host, public) = listen(list).flatMap(h => publicPort(list).map(p => (h, p))) match
      case Right(hp) => hp
      case Left(why) =>
        Console.err.println(s"${Aiace.name}: cannot start - $why")
        sys.exit(1)
    val port   = option(list, "--port").flatMap(_.toIntOption).getOrElse(Api.DefaultPort)
    val engine = option(list, "--db").map(_.toLowerCase) match
      case Some("h2") => Engine.H2
      case _          => Engine.Sqlite
    val file   = Path.of(option(list, "--db-file").getOrElse(if engine == Engine.H2 then "aiace.h2" else "aiace.sqlite"))
    val store  = RunStore.open(engine, file) match
      case Right(s) => Some(s)
      case Left(f) =>
        Console.err.println(s"${Aiace.name}: no recording - $f")
        None
    Session.open("uf-test", store = store, library = Some(app.ScenarioLibrary.beside(file))) match
      case Left(e) =>
        Console.err.println(s"${Aiace.name}: cannot start - $e")
        sys.exit(1)
      case Right(session) =>
        val api = Api(session, host, port, trusted = trusted(list), publicPort = public)
        api.start()
        sys.addShutdownHook { api.stop(); session.close() }
        val url = shown(api.url)
        println(s"${Aiace.name} - ${Aiace.title}: serving $url" + store.fold("")(s => s", recording into ${s.describe}"))
        if !list.contains("--no-browser") then
          browse(url).left.foreach(why => println(s"${Aiace.name}: open $url in a browser ($why)"))
        CountDownLatch(1).await()
