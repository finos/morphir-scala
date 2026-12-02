package morphir.knowledge.okf

import kyo.*

/** Which layer did something to a rule of a [[RulePlan]], from the broadest to the most specific. */
enum LayerOrigin derives CanEqual:

  /** The [[PolicyLayer]], and the base rules. */
  case PolicyRoot
  case BundleLayer(label: BundleLabel)
  case CommandLine

  /** The layer as a person calls it in a message, for example `the bundle design`. */
  def show: String =
    this match
      case PolicyRoot         => "the configuration"
      case BundleLayer(label) => s"the bundle ${label.value}"
      case CommandLine        => "the command line"

/** Where a layer gets rules and vocabulary from. mission-control has the same type. */
enum RuleSource:

  /**
   * A profile in code. In a plan, its `severities` apply only to its own rules. To change another rule, use the
   * severities of the layer.
   */
  case FromProfile(profile: Profile)

  /** A rule pack. An invalid one gives a `rule-pack-invalid` finding and no rules. */
  case FromPack(load: PackLoad)

/**
 * The policy root: the configuration that everything else is below. It can change any rule, and only it can allow the
 * layers below to lower a severity or to turn a rule off.
 *
 * Its severities and its disabled rules also apply to the rules that a layer below adds.
 *
 * @param overridable
 *   the rules that a layer below can lower or turn off. The base rules, and the rules that a pack of this layer marks
 *   as `overridable`, need no entry.
 */
final case class PolicyLayer(
    sources: Chunk[RuleSource] = Chunk.empty,
    severities: Chunk[(RuleName, Severity)] = Chunk.empty,
    disabled: Chunk[RuleName] = Chunk.empty,
    overridable: Chunk[RuleName] = Chunk.empty,
    options: OkfOptions = OkfOptions()
)

/**
 * A layer below the policy root. It can add rules, raise severities and replace rules. It can lower a severity or turn
 * a rule off only when the rule is overridable.
 *
 * mission-control calls it `Layer`. That name is taken in Kyo.
 */
enum RuleLayer:

  /**
   * The layer of one bundle. Everything in it is about that bundle only: its rules select only documents of the bundle,
   * the vocabulary that it adds is known only there, and its changes apply only to findings about the bundle.
   *
   * There are two exceptions, which only code can use. The `bundleKeys` and the `relations` of a [[Profile]] apply to
   * the whole run.
   */
  case ForBundle(
      label: BundleLabel,
      sources: Chunk[RuleSource] = Chunk.empty,
      severities: Chunk[(RuleName, Severity)] = Chunk.empty,
      disabled: Chunk[RuleName] = Chunk.empty
  )

  /** The options of one command. They apply to every bundle. */
  case CommandLine(
      sources: Chunk[RuleSource] = Chunk.empty,
      severities: Chunk[(RuleName, Severity)] = Chunk.empty,
      disabled: Chunk[RuleName] = Chunk.empty
  )

  def sources: Chunk[RuleSource]

  def severities: Chunk[(RuleName, Severity)]

  def disabled: Chunk[RuleName]

  def origin: LayerOrigin =
    this match
      case ForBundle(label, _, _, _) => LayerOrigin.BundleLayer(label)
      case CommandLine(_, _, _)      => LayerOrigin.CommandLine
