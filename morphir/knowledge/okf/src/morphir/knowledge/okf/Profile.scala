package morphir.knowledge.okf

import kyo.*

/**
 * Conventions that extend OKF. Every member except the name has a default, so a profile defines only what it adds.
 *
 * The library calls each hook defensively. A hook that throws contributes nothing, and the run continues. The failure
 * is a [[ProfileFailure]].
 */
trait Profile:

  /** The name in reports. Two profiles of one run must not have the same name. */
  def name: String

  /**
   * The links that this profile adds to the [[Graph]] for a document, such as links that its frontmatter implies.
   *
   * [[Graph.build]] calls it once for each readable document. A failure drops the links for that document only.
   */
  def relations(bundle: Placed, document: Concept): Chunk[Link] = Chunk.empty

/** The part of a [[Profile]] that failed. */
enum ProfileHook derives CanEqual:
  case Relations

/**
 * A [[Profile]] hook that threw an exception.
 *
 * There is one failure for each profile and hook, however often the hook failed. The message is from the first time.
 */
final case class ProfileFailure(profile: String, hook: ProfileHook, message: String) derives CanEqual
