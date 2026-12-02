package morphir.knowledge.okf

import kyo.*

/** A condition on a concept. Text is compared without letter case. mission-control has the same cases. */
enum Filter derives CanEqual:

  /** The concept has this `type`. */
  case TypeIs(conceptType: String)

  /** The concept has this status, where an absent one is `stable` (OKF v0.3 §5.4). */
  case StatusIs(status: Status)

  /** The concept has this tag. */
  case HasTag(tag: String)

  /** The concept is in the bundle with this label. A label without `/` is also the last part of a longer one. */
  case InBundle(label: BundleLabel)

  /** The frontmatter key has this value, or a list with this value. */
  case FieldIs(key: FieldKey, value: String)

/**
 * The concepts that a rule of a [[RulePack]] is about: those that match every filter. Without a filter, it is every
 * concept.
 */
final case class Selector(filters: Chunk[Filter] = Chunk.empty) derives CanEqual
