package it.grypho.scala.aiace

import org.scalatest.flatspec.AnyFlatSpec

/** The server's command line (AIACE F_0177). */
class ServerMainSpec extends AnyFlatSpec:

  "The server" should "listen on loopback unless told --listen any, and refuse any other address" in {
    assert(ServerMain.listen(Nil) == Right(ServerMain.Loopback))
    assert(ServerMain.listen(List("--listen", "local")) == Right(ServerMain.Loopback))
    assert(ServerMain.listen(List("--port", "0", "--listen", "any")) == Right(ServerMain.Everywhere))
    assert(ServerMain.listen(List("--listen", "10.0.0.1")).isLeft)
  }

  it should "trust the network only when told, and take a public port within range (AIACE F_0217)" in {
    assert(!ServerMain.trusted(List("--listen", "any")))
    assert(ServerMain.trusted(List("--listen", "any", "--trusted-network")))
    assert(ServerMain.publicPort(Nil) == Right(None))
    assert(ServerMain.publicPort(List("--public-port", "9090")) == Right(Some(9090)))
    assert(ServerMain.publicPort(List("--public-port", "0")).isLeft)
    assert(ServerMain.publicPort(List("--public-port", "65536")).isLeft)
    assert(ServerMain.publicPort(List("--public-port", "x")).isLeft)
  }

  it should "print an address a browser reaches when it listens on every interface" in {
    assert(ServerMain.shown("http://0.0.0.0:8080/") == "http://localhost:8080/")
    assert(ServerMain.shown("http://127.0.0.1:8080/") == "http://127.0.0.1:8080/")
  }
