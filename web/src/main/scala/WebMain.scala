package it.grypho.scala.aiace

import org.scalajs.dom

/** The browser client's entry point: renders the page into the `#app` element (AIACE F_0023). */
object WebMain:

  /** Starts the page, or says why it cannot.
   *
   *  @param args unused
   */
  def main(args: Array[String]): Unit =
    Option(dom.document.getElementById("app")) match
      case Some(root) => ui.Page.start(root)
      case None       => println(s"${Aiace.name}: no #app element on this page")
