package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.{PackProfile, PackReader, PackRules}

/**
 * One rule of a [[RulePack]].
 *
 * @param description
 *   text for people
 * @param overridable
 *   whether the pack lets a more specific layer lower the severity or turn the rule off. It has a meaning only in a
 *   pack of the policy root.
 * @param replaces
 *   the rule of a lower layer that this rule takes the place of
 * @param line
 *   where the rule starts in the pack
 */
final case class PackRule private[okf] (
    name: RuleName,
    severity: Severity,
    description: Maybe[String],
    selector: Selector,
    check: PackCheck,
    overridable: Boolean,
    replaces: Maybe[RuleName],
    line: Int
) derives CanEqual:

  /** The rule with its default severity, to run as any other rule. */
  def toRule: Rule = PackRules.toRule(this)

/**
 * Validation rules as data, in the YAML format of mission-control v0.3.0. [[RulePack.parse]] is the only way to make
 * one, so its rules are valid, and their names are different.
 *
 * @param name
 *   the value of the key `pack`
 * @param description
 *   text for people
 */
final case class RulePack private[okf] (
    origin: PackOrigin,
    name: String,
    description: Maybe[String],
    vocabulary: Chunk[KeyDefinition],
    rules: Chunk[PackRule],
    tests: Chunk[PackTest]
) derives CanEqual:

  /**
   * The pack as a profile, to validate with. It has the name, the vocabulary and the rules of the pack, in one rule
   * set. [[PackRule.overridable]] and [[PackRule.replaces]] have no effect here, only in a [[RulePlan]].
   */
  def profile: Profile = PackProfile(PackLoad.Loaded(this))

object RulePack:

  /**
   * Reads the text of a pack. It fails for the first rule of the format that the text breaks, and every key that the
   * format does not define is such a break. When a mapping has a key two times, the first one counts, as in
   * mission-control.
   *
   * @param origin
   *   the path of the pack, for reports
   */
  def parse(origin: PackOrigin, text: String): Result[PackError, RulePack] = PackReader.read(origin, text)
