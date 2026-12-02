package morphir.knowledge.okf

import kyo.*

/** The direction in which [[Graph.related]] follows the edges. mission-control has the same type. */
enum LinkDirection derives CanEqual:

  /** The edges from a document: what it relies on. */
  case Outgoing

  /** The edges to a document: what relies on it. */
  case Incoming

  case Both

/**
 * The number of steps that [[Graph.related]] goes from its start documents, which is 1 or more. mission-control has the
 * same type.
 */
opaque type RelatedDepth = Int

object RelatedDepth:

  given CanEqual[RelatedDepth, RelatedDepth] = CanEqual.derived

  /** One step: the direct neighbours. */
  val one: RelatedDepth = 1

  def parse(steps: Int): Result[OkfError, RelatedDepth] =
    if steps >= 1 then Result.succeed(steps) else Result.fail(OkfError.InvalidDepth(steps))

  extension (depth: RelatedDepth)
    /** The depth as a number. */
    def steps: Int = depth

/**
 * What [[Graph.supersession]] finds (OKF v0.3 §5.4).
 *
 * mission-control's `Bundle::replacement_of` gives only the replacement. It gives none for a cycle, and the last
 * concept of the chain for a broken path.
 */
enum Supersession derives CanEqual:

  /** The document is not a concept with `status: deprecated`, so its `superseded_by` has no meaning. */
  case NotDeprecated

  /** The concept is deprecated, and it has no `superseded_by`. */
  case NoReplacement

  /**
   * The concept at the end of the chain. It is itself deprecated when it has no `superseded_by`, because then the chain
   * has nothing more to offer.
   */
  case Current(key: DocKey)

  /**
   * The chain comes back to a concept that it already passed. The keys are the concepts of the cycle, in chain order.
   */
  case Cycle(keys: Chunk[DocKey])

  /**
   * The `superseded_by` of `from` does not resolve to a concept of its bundle. The path is as [[PathResolution]] gives
   * it, for example `/missing.md`.
   */
  case Broken(from: DocKey, path: String)
