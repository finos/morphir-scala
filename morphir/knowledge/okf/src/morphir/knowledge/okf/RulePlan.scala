package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.PlanMerge

/**
 * One rule of a [[RulePlan]], with where it comes from and what the layers did to it.
 *
 * @param description
 *   text for people, from a pack
 * @param defaultSeverity
 *   the severity before any layer changed it
 * @param severityLayer
 *   the layer that set the severity. It is absent for the default one.
 * @param source
 *   the name of the rule set or the profile, or the path of the pack, that defines the rule
 * @param overridable
 *   whether a layer below the policy root can lower the severity or turn the rule off
 * @param replaces
 *   the rule that this one takes the place of
 * @param replacedBy
 *   the rule that takes the place of this one
 * @param disabledBy
 *   the layer that turned the rule off
 */
final case class PlannedRule(
    name: RuleName,
    description: Maybe[String],
    defaultSeverity: Severity,
    severity: Severity,
    severityLayer: Maybe[LayerOrigin],
    source: String,
    definedIn: LayerOrigin,
    overridable: Boolean,
    replaces: Maybe[RuleName],
    replacedBy: Maybe[RuleName],
    disabledBy: Maybe[LayerOrigin]
) derives CanEqual:

  /** Whether the rule runs: no layer turned it off, and no rule replaced it. */
  def isActive: Boolean = replacedBy.isEmpty && disabledBy.isEmpty

/** The rules that a [[RulePlan]] has for a bundle, in the order in which the layers define them. */
final case class EffectiveRules(rules: Chunk[PlannedRule]) derives CanEqual:

  /** The rules that run. */
  def active: Chunk[PlannedRule] = rules.filter(_.isActive)

  def rule(name: RuleName): Maybe[PlannedRule] = Maybe.fromOption(rules.find(_.name == name))

/**
 * The result of merging rule layers, to validate with [[Okf.validate]] or [[Okf.validateAt]].
 *
 * A bundle layer applies to one bundle, so the rules can be different in each bundle. mission-control has the same
 * type, and needs one merge for each bundle that has its own layer.
 *
 * @param findings
 *   what the merge reports, in the order of the layers. Validation reports them too.
 *   - `rule-override-refused` (warning): a layer tried something that it must not do.
 *   - `rule-disabled` (information): a layer below the policy root turned a rule off.
 *   - `rule-pack-invalid` (error): a pack does not parse, or a rule replaces one that no layer below has.
 *
 * Only the policy root can change these three.
 * @param config
 *   the changes of the policy root to rules that no layer defines, such as `rule-failed`, and its options
 */
final class RulePlan private (
    private[okf] val merged: PlanMerge.Merged,
    val findings: Chunk[Finding],
    val config: ValidationConfig
):

  /**
   * The profiles of all layers, in order, with one for each rule pack. A caller that gives them to [[Bundle.load]] and
   * [[Graph.build]] gets the documents and the links that a validation with this plan sees.
   */
  def profiles: Chunk[Profile] = merged.profiles

  /** The rules for a bundle without its own layer, and for a subject outside every bundle. */
  def defaults: EffectiveRules = merged.defaults

  /** The rules for a bundle. They are the [[defaults]] when no layer is for it. */
  def forBundle(label: BundleLabel): EffectiveRules = merged.forBundle(label)

object RulePlan:

  /**
   * Merges the layers in this order: the base rules, the policy root, the bundle layers, and the command line. Layers
   * of one kind keep their order. Equal layers always give equal rules and findings.
   *
   * A name belongs to the first layer that defines it. A later definition is refused, also when it is in another pack
   * of the same layer. A rule of a pack can instead name a rule that it `replaces`.
   *
   * @param base
   *   the rule sets that always run, such as those of [[RuleSets]]. Every layer can override them.
   */
  def merge(
      base: Chunk[RuleSet],
      policy: PolicyLayer = PolicyLayer(),
      layers: Chunk[RuleLayer] = Chunk.empty
  ): RulePlan =
    val merged = PlanMerge.merge(base, policy, layers)
    new RulePlan(merged, merged.findings, merged.config)
