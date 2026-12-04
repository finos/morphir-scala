package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.okf.StorePath

/**
 * A reference that would name something else after a change.
 *
 * @param document
 *   the file as it is named before the change
 * @param reference
 *   the reference as written, with its key when it is in the frontmatter
 */
final case class ReferenceChange(
    document: StorePath,
    line: Maybe[Int],
    reference: String,
    before: String,
    after: String
) derives CanEqual:

  def show: String =
    s"${document.value}${line.fold("")(number => s":$number")}: $reference names $before, and would name $after"
