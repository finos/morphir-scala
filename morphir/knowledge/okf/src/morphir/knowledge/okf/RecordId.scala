package morphir.knowledge.okf

import kyo.*

/**
 * The area in front of the number of a [[RecordId]], such as `UI`: an upper-case ASCII letter, and then one or more
 * upper-case ASCII letters or digits. mission-control has no prefixes.
 */
opaque type IdPrefix = String

object IdPrefix:

  given CanEqual[IdPrefix, IdPrefix] = CanEqual.derived

  given Ordering[IdPrefix] = Ordering.String

  def parse(text: String): Result[OkfError, IdPrefix] =
    if Form.matches(text) then Result.succeed(text) else Result.fail(OkfError.InvalidIdPrefix(text))

  private val Form = "[A-Z][A-Z0-9]+".r

  /** The group of a pattern for [[RecordId]], which is null when it is not there. */
  private[okf] def ofGroup(group: String): Maybe[IdPrefix] = Maybe(group)

  extension (prefix: IdPrefix)
    /** The prefix as text. */
    def value: String = prefix

/**
 * The id of a record of a [[Register]], such as `0002` or `UI-0002`. `0002` and `UI-0002` are different ids.
 *
 * @param number
 *   the number with zeros in front, up to the width of the register
 */
final case class RecordId private (prefix: Maybe[IdPrefix], number: String) derives CanEqual:

  def show: String = prefix.map(area => s"${area.value}-$number").getOrElse(number)

object RecordId:

  /** Ids without a prefix are first, and each prefix counts on its own. */
  given Ordering[RecordId] = Ordering.by(id => (id.prefix.map(_.value).getOrElse(""), id.number.length, id.number))

  private val Start = "(?:([A-Z][A-Z0-9]+)-)?([0-9]+).*".r

  private val Complete = "(?:([A-Z][A-Z0-9]+)-)?([0-9]+)".r

  /** The id at the start of a file name. */
  private[okf] def ofFileName(name: String, width: Int): Maybe[RecordId] =
    name match
      case Start(prefix, digits) => Present(of(prefix, digits, width))
      case _                     => Absent

  /** The id that a complete text is. */
  private[okf] def ofText(text: String, width: Int): Maybe[RecordId] =
    text match
      case Complete(prefix, digits) => Present(of(prefix, digits, width))
      case _                        => Absent

  /** The id after the highest one, or the first one. A number can have more digits than an `Int` or a `Long`. */
  private[okf] def after(prefix: Maybe[IdPrefix], highest: Maybe[RecordId], width: Int): RecordId =
    RecordId(prefix, padded((highest.map(id => BigInt(id.number)).getOrElse(BigInt(0)) + 1).toString, width))

  private def of(prefix: String, digits: String, width: Int): RecordId =
    RecordId(IdPrefix.ofGroup(prefix), padded(digits.dropWhile(_ == '0'), width))

  private def padded(number: String, width: Int): String = "0" * (width - number.length) + number
