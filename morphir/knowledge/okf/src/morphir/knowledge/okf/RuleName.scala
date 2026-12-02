package morphir.knowledge.okf

import kyo.*

/**
 * The name of a validation rule in kebab case, for example `link-broken`: groups of lower-case ASCII letters and digits
 * with one `-` between them. mission-control has the same type, and the built-in rules have its names.
 */
opaque type RuleName = String

object RuleName:

  given CanEqual[RuleName, RuleName] = CanEqual.derived

  given Ordering[RuleName] = Ordering.String

  def parse(text: String): Result[OkfError, RuleName] =
    if KebabCase.matches(text) then Result.succeed(text) else Result.fail(OkfError.InvalidRuleName(text))

  private val KebabCase = "[a-z0-9]+(?:-[a-z0-9]+)*".r

  /** A name that this library writes in its own code. */
  private[okf] def builtin(name: String): RuleName = name

  extension (name: RuleName)
    /** The name as text. */
    def value: String = name
