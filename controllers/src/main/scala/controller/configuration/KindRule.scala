package it.grypho.scala.aiace
package controller
package configuration

/** How a [[KindRule.Requires]] finds the parameter it needs (AIACE F_0234). */
enum Matching:
  /** The same member's: `position_target_<mv>` beside `position_<mv>`. */
  case SameMember
  /** Any member's, whose value is the output the rule's own parameter names: the `loop_<cv>` moving the valve that
   *  `position_<mv>` names. */
  case ValueIsOutput

  /** As `kinds.json` writes it. */
  def label: String = this match
    case SameMember    => "sameMember"
    case ValueIsOutput => "valueIsOutput"

/** A structural rule of a kind's configuration parameters (AIACE F_0234, contract 2.4): what the application refuses beyond each
 *  parameter's own type, stated in `kinds.json` so that SIGMA refuses it first. A closed vocabulary - a new type is a
 *  contract minor issue. Each message is the application's own refusal text on the placeholders: `<cv>` and `<mv>` the
 *  member's alias, `<value>` the output the rule's parameter names. Each kind's are its provider's
 *  ([[KindProvider.rules]]), made by the very functions its checks refuse with.
 */
enum KindRule:
  /** At least one parameter of the templates is given.
   *
   *  @param templates the templates
   *  @param message   the refusal
   */
  case AtLeastOne(templates: Vector[String], message: String)
  /** A CV's parameter of the template is given only for a CV of the roles.
   *
   *  @param template the template, scope `cv`
   *  @param roles    the CV roles admitted, as the file writes them
   *  @param message  the refusal
   */
  case CvRole(template: String, roles: Vector[String], message: String)
  /** A parameter of the template is given only with the one it needs.
   *
   *  @param template the template
   *  @param needs    the template of the parameter it needs
   *  @param matching how that parameter is found
   *  @param message  the refusal
   */
  case Requires(template: String, needs: String, matching: Matching, message: String)

  /** The rule's type, as `kinds.json` writes it. */
  def label: String = this match
    case _: AtLeastOne => "atLeastOne"
    case _: CvRole     => "cvRole"
    case _: Requires   => "requires"

  /** The refusal, on the placeholders. */
  def message: String
