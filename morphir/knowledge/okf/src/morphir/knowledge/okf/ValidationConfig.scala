package morphir.knowledge.okf

import kyo.*

/**
 * Choices that OKF leaves to the consumer, for the rules that need them.
 *
 * @param countIndexLinks
 *   whether a rule about orphans counts the links from index documents. See [[Graph.orphans]]. No built-in rule reads
 *   it.
 */
final case class OkfOptions(countIndexLinks: Boolean = false) derives CanEqual

/**
 * How a caller adjusts a validation run. A name that no active rule has gives a `validation-config-unknown-rule`
 * finding.
 *
 * @param severities
 *   the severity of each named rule, instead of the one that the rule or a profile gives it
 * @param disabled
 *   the rules that do not run
 */
final case class ValidationConfig(
    severities: Map[RuleName, Severity] = Map.empty,
    disabled: Set[RuleName] = Set.empty,
    options: OkfOptions = OkfOptions()
) derives CanEqual

object ValidationConfig:

  /** Every rule runs, with its default severity. */
  val empty: ValidationConfig = ValidationConfig()
