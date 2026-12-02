package morphir.knowledge.okf

import kyo.*

/**
 * A frontmatter key that a producer defines.
 *
 * @param key
 *   a letter, a digit or `_`, and then letters, digits, `_`, `.` and `-`
 * @param values
 *   the allowed values, or none when every value is allowed
 */
final case class KeyDefinition(key: String, values: Chunk[String] = Chunk.empty, description: String = "")
    derives CanEqual

/**
 * The frontmatter keys that have a meaning in one validation run: the keys of OKF v0.3, and the keys that profiles
 * define. A key that starts with `x-` is an extension key (§4.1), and is always known.
 *
 * A key can be known in one bundle only, so a lookup takes the bundle of the document.
 */
final class Vocabulary private (
    conceptKeys: Set[String],
    bundleKeys: Set[String],
    ofBundle: Map[BundleLabel, Set[String]]
):

  /** Whether a key has a meaning in the concepts of a bundle. */
  def knows(bundle: BundleLabel, key: String): Boolean =
    Vocabulary.isExtension(key) || conceptKeys.contains(key) || ofBundle.get(bundle).exists(_.contains(key))

  /** Whether a key has a meaning in a bundle-root `index.md` (§8.1). */
  def knowsBundleKey(key: String): Boolean = Vocabulary.isExtension(key) || bundleKeys.contains(key)

  /** This vocabulary with more keys for the concepts of one bundle. */
  def withKeys(bundle: BundleLabel, keys: Chunk[KeyDefinition]): Vocabulary =
    val known = ofBundle.getOrElse(bundle, Set.empty)
    Vocabulary(conceptKeys, bundleKeys, ofBundle.updated(bundle, known ++ keys.map(_.key)))

  /** This vocabulary with more keys for every bundle. */
  def withKeys(concepts: Chunk[KeyDefinition], bundles: Chunk[KeyDefinition]): Vocabulary =
    Vocabulary(conceptKeys ++ concepts.map(_.key), bundleKeys ++ bundles.map(_.key), ofBundle)

object Vocabulary:

  /** The keys that OKF v0.3 defines. */
  val okf: Vocabulary = Vocabulary(
    conceptKeys = Set(
      "type",
      "title",
      "description",
      "resource",
      "tags",
      "sources",
      "usage_window",
      "generated",
      "verified",
      "status",
      "superseded_by",
      "stale_after",
      "runtime",
      "parameters",
      "computation",
      "executor",
      "attester"
    ),
    bundleKeys = Set("okf_version", "title", "description", "license"),
    ofBundle = Map.empty
  )

  private def isExtension(key: String): Boolean = key.startsWith("x-")
