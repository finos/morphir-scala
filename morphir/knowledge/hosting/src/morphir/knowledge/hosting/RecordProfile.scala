package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.hosting.internal.{DecisionRules, IntentRules, RecordRules}
import morphir.knowledge.okf.*

/** The two registers that a [[RecordProfile]] knows. */
enum RecordType derives CanEqual:

  /** A decision record says why something is as it is. A later record supersedes it, and nobody edits it. */
  case Decision

  /** An intent is work that the project means to do, with a state. */
  case Intent

/**
 * The rules for decision records and intents.
 *
 * The keys of both registers are known in every case, so a check of the decisions does not report a key of an intent.
 * The rules read their configuration from the root index of a bundle, as the registers do.
 *
 * For both registers:
 *   - `record-prefix-invalid` (error): an entry of `record_prefixes` is not a prefix with a text.
 *   - `superseded-by-id` (warning): `superseded_by` is a record id and not a path.
 *
 * For decision records:
 *   - `decision-no-id` (error): the file name does not start with an id.
 *   - `decision-duplicate-id` (error): another record of the bundle has the same id.
 *   - `decision-prefix-unregistered` (error): the root index does not register the prefix of the id.
 *   - `decision-state-unknown` (error): there is no `state`, or it is not one of the register.
 *   - `decision-decided-missing` (warning): there is no `decided` date.
 *   - `decision-withdrawn-no-reason` (error): a withdrawn decision has no `reason`.
 *   - `decision-superseded-no-successor` (error): a superseded decision has no `superseded_by`.
 *   - `decision-superseded-unknown`, `decision-supersedes-unknown` (error): `superseded_by`, or an entry of
 *     `supersedes`, names no record of the bundle.
 *   - `decision-supersede-not-mutual` (warning): only one of two records names the other.
 *
 * For intents, in the bundles whose root index has `intent: true`:
 *   - `intent-state-missing`, `intent-kind-missing` (error): there is no `state` or no `kind`, or it is not a known
 *     one.
 *   - `intent-created-missing`, `intent-state-since-missing` (error): there is no such date.
 *   - `intent-duplicate-id` (warning), `intent-prefix-unregistered` (error): as for decisions.
 *   - `intent-released-no-capability` (error): released work that a user sees names no `capability`. For other work it
 *     is `intent-released-no-capability-internal` (warning).
 *   - `intent-capability-malformed`, `intent-capability-unresolved` (error): the `capability` is not
 *     `bundle-label:/path.md`, or names no concept.
 *   - `intent-cancelled-no-reason` (error): a cancelled intent has no `reason`.
 *   - `intent-superseded-no-successor`, `intent-superseded-unknown` (error): as for decisions.
 *   - `intent-stale` (warning): an intent is in an active state for more than `stale_after_days` days, or 60.
 *   - `intent-artifact-not-purl` (warning): an entry of `artifacts` is not a Package URL.
 *   - `intent-no-system`, `intent-no-capability-bundle` (warning): the root index does not have `system` or
 *     `capability_bundle`.
 *
 * @param checks
 *   the registers whose rules run
 * @param mirrors
 *   the policy of the [[CheckPlan]]. A document that is copied from another repository is not a record here, so it has
 *   no part in an id or a successor.
 */
final class RecordProfile(checks: Set[RecordType], mirrors: MirrorPolicy = MirrorPolicy.none) extends Profile:

  def name: String = "records"

  override def vocabulary: Chunk[KeyDefinition] = RecordRules.conceptKeys

  override def bundleKeys: Chunk[KeyDefinition] = RecordRules.bundleKeys

  override def ruleSets: Chunk[RuleSet] =
    val selected = Chunk(RecordType.Decision, RecordType.Intent).filter(checks.contains)
    val rules    = selected.flatMap {
      case RecordType.Decision => DecisionRules(mirrors).rules
      case RecordType.Intent   => IntentRules(mirrors).rules
    }
    if selected.isEmpty then Chunk.empty
    else Chunk(RuleSet(name, RecordRules(selected.map(RecordProfile.register), mirrors).rules ++ rules))

object RecordProfile:

  /** The concepts of the type `Decision Record`, in any bundle. */
  val decisions: Register = register(
    Register.of(
      name = "decisions",
      conceptType = "Decision Record",
      states = Chunk("Proposed", "Accepted", "Superseded", "Withdrawn"),
      supersededStates = Chunk("Superseded"),
      supersedesKey = Present("supersedes"),
      prefixesKey = Present("record_prefixes"),
      formerIdsKey = Present("former_ids")
    )
  )

  /** The concepts of the type `Intent`, in the bundles whose root index has `intent: true`. */
  val intents: Register = register(
    Register.of(
      name = "intents",
      conceptType = "Intent",
      states = Chunk("Backlog", "Refinement", "InProgress", "Released", "Cancelled", "Superseded"),
      supersededStates = Chunk("Superseded"),
      bundleFlag = Present("intent"),
      prefixesKey = Present("record_prefixes"),
      formerIdsKey = Present("former_ids")
    )
  )

  def register(of: RecordType): Register =
    of match
      case RecordType.Decision => decisions
      case RecordType.Intent   => intents

  private def register(made: Result[OkfError, Register]): Register =
    made.getOrElse(throw IllegalStateException(s"a register of this library is not valid: $made"))
