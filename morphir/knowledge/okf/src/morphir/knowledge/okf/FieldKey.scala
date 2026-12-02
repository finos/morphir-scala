package morphir.knowledge.okf

import kyo.*

/**
 * A frontmatter key that a [[RulePack]] or a [[Profile]] can name: a letter, a digit or `_`, and then letters, digits,
 * `_`, `.` and `-`. mission-control has the same type.
 *
 * A document can have any YAML text as a key. This is the rule for a key that somebody defines.
 */
opaque type FieldKey = String

object FieldKey:

  given CanEqual[FieldKey, FieldKey] = CanEqual.derived

  given Ordering[FieldKey] = Ordering.String

  def parse(text: String): Result[OkfError, FieldKey] =
    if Key.matches(text) then Result.succeed(text) else Result.fail(OkfError.InvalidFieldKey(text))

  private val Key = "[A-Za-z0-9_][A-Za-z0-9_.-]*".r

  extension (key: FieldKey)
    /** The key as text. */
    def value: String = key
