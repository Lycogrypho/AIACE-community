package it.grypho.scala.aiace
package plantmodel

import contract.{DescriptorFailure, ParameterFailure}

/** Why an equation-defined plant model document was refused (AIACE DesignNotes Q20). The loader reports every
 *  one it finds, not the first; `where` names the section and entry, e.g. `algebra Q_f`.
 */
enum LoadFailure:
  /** Not JSON, or not this document's shape - a missing field, a wrong type, an unknown key. */
  case Malformed(detail: String)
  /** A `format` this version does not read. */
  case UnsupportedFormat(found: Int)
  /** A name used by two entries, in any sections. */
  case DuplicateName(name: String)
  /** A name Leonardo does not read as one variable: not an identifier, or a reserved word (`max`). */
  case NotAVariableName(name: String)
  /** A descriptor refused by the contract's checks. */
  case Descriptor(failure: DescriptorFailure)
  /** A parameter specification refused by the contract's checks. */
  case Parameter(failure: ParameterFailure)
  /** An expression that does not parse. */
  case ParseError(where: String, expression: String, message: String)
  /** A free name that is no parameter, MV, state or algebra entry - or a function Leonardo lacks. */
  case UnknownName(where: String, name: String)
  /** An algebra entry used before its definition: entries may use only those above them. */
  case ForwardReference(where: String, name: String)
  /** An expression Leonardo parses but cannot compile to a number. */
  case NotCompilable(where: String, expression: String)
  /** An alarm condition that is not one comparison (`<`, `>`, `<=`, `>=`). */
  case NotAComparison(alarm: String, condition: String)
  /** An alarm effect on a name that is no parameter. */
  case UnknownParameter(where: String, name: String)
  /** A phase presetting a name that is no MV. */
  case UnknownMv(phase: String, name: String)
  /** A phase presetting an MV outside its range. */
  case PresetOutOfRange(phase: String, name: String, value: Double)
  /** An integration method or sub-step count this version does not run. */
  case Integration(detail: String)
  /** The unknowns have no certified root at the initial state (AIACE F_0037). */
  case Unsolved(detail: String)
  /** A section that must not be empty (MVs, PVs). */
  case Empty(section: String)
