package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.FieldValues

import java.util.Locale

/** A condition on a concept. Text is compared without letter case. mission-control has the same cases. */
enum Filter derives CanEqual:

  /** The concept has this `type`. */
  case TypeIs(conceptType: String)

  /** The concept has this status, where an absent one is `stable` (OKF v0.3 §5.4). */
  case StatusIs(status: Status)

  /** The concept has this tag. */
  case HasTag(tag: String)

  /** The concept is in the bundle with this label. A label without a `/` also matches the last part of a longer one. */
  case InBundle(label: BundleLabel)

  /** The frontmatter key has this value as written, or a list with this value. */
  case FieldIs(key: FieldKey, value: String)

  /** Whether the condition is true for a document of the bundle. */
  def matches(bundle: Placed, document: Concept): Boolean =
    this match
      case TypeIs(conceptType) => document.frontmatter.`type`.exists(Filter.same(_, conceptType))
      case StatusIs(status)    => Filter.same(document.effectiveStatus.raw, status.raw)
      case HasTag(tag)         => document.frontmatter.tags.exists(Filter.same(_, tag))
      case InBundle(label)     =>
        val name = bundle.label.value
        Filter.same(name, label.value) || Filter.same(name.drop(name.lastIndexOf('/') + 1), label.value)
      case FieldIs(key, value) => FieldValues.texts(document, key).exists(Filter.same(_, value))

object Filter:

  private def same(left: String, right: String): Boolean =
    left.toLowerCase(Locale.ROOT) == right.toLowerCase(Locale.ROOT)

/**
 * The concepts that a rule of a [[RulePack]] is about: those that match every filter. Without a filter, it is every
 * concept.
 */
final case class Selector(filters: Chunk[Filter] = Chunk.empty) derives CanEqual:

  /** Whether the document is a concept (OKF v0.3 §3.2) that matches every filter. */
  def matches(bundle: Placed, document: Concept): Boolean =
    document.kind == DocKind.Concept && filters.forall(_.matches(bundle, document))
