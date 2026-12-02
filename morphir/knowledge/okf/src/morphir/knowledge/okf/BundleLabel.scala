package morphir.knowledge.okf

import kyo.*

/**
 * The name of a bundle in a [[Knowledge]], for example `acme` or `morphir/ir`.
 *
 * It has one or more segments with `/` between them. No segment is empty or holds a `:` or a line break, so a reference
 * such as `morphir/ir:/tables/orders.md` has one reading. These are the rules of mission-control's `BundleLabel`.
 */
opaque type BundleLabel = String

object BundleLabel:

  given CanEqual[BundleLabel, BundleLabel] = CanEqual.derived

  given Ordering[BundleLabel] = Ordering.String

  def parse(text: String): Result[OkfError, BundleLabel] =
    if text.split("/", -1).forall(isSegment) then Result.succeed(text) else Result.fail(OkfError.InvalidLabel(text))

  private def isSegment(text: String): Boolean = text.nonEmpty && !text.exists(char => ":\r\n".contains(char))

  extension (label: BundleLabel)
    /** The label as text. */
    def value: String = label
