package morphir.knowledge.okf

import kyo.*

/**
 * The path of a [[RulePack]] as the caller gives it, for example `rules/decisions.yaml`. It is not blank.
 *
 * The library does not read the file. The path is text for reports, and can be absolute or outside the store.
 * mission-control has the same type.
 */
opaque type PackOrigin = String

object PackOrigin:

  given CanEqual[PackOrigin, PackOrigin] = CanEqual.derived

  def parse(text: String): Result[OkfError, PackOrigin] =
    if text.isBlank then Result.fail(OkfError.InvalidPackOrigin(text)) else Result.succeed(text)

  extension (origin: PackOrigin)
    /** The path as text. */
    def value: String = origin
