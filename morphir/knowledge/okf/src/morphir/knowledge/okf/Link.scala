package morphir.knowledge.okf

import kyo.*

/** What a link destination is, from its text alone (OKF v0.3 §6). mission-control has the same type. */
enum LinkKind derives CanEqual:

  /** A URI with a scheme, such as `https:` or `mailto:`. */
  case External

  /** A fragment of the same document, such as `#schema`. */
  case Anchor

  /** A path from the bundle root, such as `/tables/customers.md`. */
  case BundleRooted

  /** A path from the directory of the file that holds the link. */
  case Relative

object LinkKind:

  def of(destination: String): LinkKind =
    if destination.startsWith("#") then Anchor
    else if destination.startsWith("/") then BundleRooted
    else if OkfPath.hasScheme(destination) then External
    else Relative

/**
 * A link from a document, before its destination is resolved.
 *
 * [[Concept.links]] gives the links of a body (OKF v0.3 §6.1). A [[Profile]] makes the links that it adds to the
 * [[Graph]]. mission-control has the same type, and it keeps the origin of a link where [[Edge]] has an [[EdgeKind]].
 *
 * @param destination
 *   the destination with its fragment and its query. The Markdown parser percent-encodes the characters that a URI
 *   cannot hold, so `[x](<my notes.md>)` has the destination `my%20notes.md`.
 * @param line
 *   the line in the file, counted from 1 and frontmatter included
 */
final case class Link(text: String, destination: String, line: Maybe[Int] = Absent) derives CanEqual:

  def kind: LinkKind = LinkKind.of(destination)

/**
 * Where a link or a path field points (OKF v0.3 §6). mission-control has the same type, without [[Target.Directory]].
 */
enum Target derives CanEqual:

  /** A Markdown file of a bundle: a concept, an index, a log, another document, or one that could not be read. */
  case Document(key: DocKey)

  /** Another file that the [[Knowledge]] knows: an asset of a bundle, a stray, or one of its other paths. */
  case Asset(path: StorePath)

  /**
   * A directory that holds a bundle or a file that the [[Knowledge]] knows, or one of its other paths. OKF says that a
   * link to a directory is valid (v0.3 §6.1).
   */
  case Directory(path: StorePath)

  /**
   * Nothing that the [[Knowledge]] knows, so the link is broken. The path is absent when the destination is empty or
   * climbs above the root of the store.
   */
  case Missing(path: Maybe[StorePath])

  /** A URI with a scheme, as written. */
  case External(uri: String)

  /** A fragment of the same document, without its `#`. */
  case Anchor(fragment: String)
