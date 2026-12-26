package it.grypho.scala.aiace

/** The wire between the server and the browser (AIACE DesignNotes Q2, AIACE O9, AIACE Q37): the commands the browser posts,
 *  the messages the server streams, and the state it serves - one definition, cross-built, with upickle
 *  codecs. Not part of the controllers' contract: a controller never imports it (checkImportSeam).
 */
package object protocol
