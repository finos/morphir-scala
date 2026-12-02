package morphir.knowledge.okf

import kyo.*

/**
 * The address of a document in a [[Knowledge]]. mission-control has the same type.
 *
 * @param path
 *   the path from the bundle root. It starts with `/`, as a bundle-rooted link does (OKF v0.3 §6). [[Concept.path]]
 *   does not, so use [[Placed.key]] or [[DocKey.apply]] to go from one to the other.
 */
final case class DocKey private (bundle: BundleLabel, path: String) derives CanEqual:

  /** The label and the path with a `:` between them, for example `acme:/orders.md`. */
  def show: String = s"${bundle.value}:$path"

object DocKey:

  /** Keys sort by bundle label and then by path. */
  given Ordering[DocKey] = Ordering.by(key => (key.bundle, key.path))

  /** The leading `/` of `path` is optional here. */
  def apply(bundle: BundleLabel, path: String): DocKey = new DocKey(bundle, s"/${path.stripPrefix("/")}")
