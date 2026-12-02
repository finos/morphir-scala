package morphir.knowledge.okf

import kyo.*

/**
 * One footnote reference in a concept body. A footnote whose label is the `id` of a `sources` entry attributes a claim
 * to that source (OKF v0.3 §5.1). Any other footnote is an ordinary note.
 *
 * @param label
 *   the label as the reference writes it
 * @param line
 *   the line of the file. It is absent when the body was built by hand, and so has no positions.
 * @param source
 *   the first `sources` entry whose `id` is exactly the label, letter case included
 */
final case class Citation(label: String, line: Maybe[Int], source: Maybe[SourceRef]) derives CanEqual
