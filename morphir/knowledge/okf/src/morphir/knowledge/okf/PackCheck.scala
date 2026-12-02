package morphir.knowledge.okf

import kyo.*

/** What a rule of a [[RulePack]] checks in each selected concept. mission-control calls it `Check`. */
enum PackCheck derives CanEqual:

  /** `require`: the concept has a value for each key. There is one finding for each key without one. */
  case Require(fields: Chunk[FieldKey])

  /**
   * `field` and `one-of`: each value of the key is one of the allowed values, without letter case. There is one finding
   * for each value that is not. A concept without the key passes.
   */
  case OneOf(field: FieldKey, allowed: Chunk[String])

  /** `links`: the concept links to at least `min` and at most `max` different documents that `to` selects. */
  case Links(to: Selector, min: Int, max: Maybe[Int])

  /** `unique`: no other selected concept has a value of the key that this one has, without letter case. */
  case Unique(field: FieldKey)

  /** `section`: the concept has a heading with this text, without letter case. */
  case Section(heading: String)
