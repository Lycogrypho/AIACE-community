package it.grypho.scala.aiace
package controller

/** A controller's configuration read from the `CM_AC` contract's file (AIACE F_0166, AIACE DesignNotes 13.5, 13.11): an
 *  [[configuration.Entry]] of the file and the PLC's [[configuration.ParameterSet]] make the kind and its parameter
 *  values ([[configuration.Configure]]); the file's format - its version, alias rule and roles - is
 *  [[configuration.FileFormat]], which the contract's released files state. Every refusal is a
 *  [[configuration.ConfigurationFailure]], all of them at once.
 */
package object configuration
