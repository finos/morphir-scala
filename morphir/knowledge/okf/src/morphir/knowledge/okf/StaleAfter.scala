package morphir.knowledge.okf

import kyo.*

/** The instant from which a concept must be checked again (OKF v0.3 §5.5). */
enum StaleAfter derives CanEqual:

  case At(instant: Instant)

  /** A value that is not an RFC 3339 date or date-time, kept as written. It never counts as fresh. */
  case Malformed(raw: String)

  def isStale(now: Instant): Boolean =
    this match
      case At(instant)  => now >= instant
      case Malformed(_) => true

object StaleAfter:

  private val Date     = """(\d{4}-\d{2}-\d{2})""".r
  private val DateTime =
    """(\d{4}-\d{2}-\d{2})[Tt]((?:[01]\d|2[0-3]):[0-5]\d:[0-5]\d)(\.\d+)?(?:[Zz]|([+-])([01]\d|2[0-3]):([0-5]\d))""".r

  /**
   * Reads the two forms that §5 gives a timestamp key: a date, which is the start of that day in UTC, and a date-time
   * with an offset.
   *
   * The offset is applied here, because whether `Instant.parse` accepts one depends on the `java.time` implementation.
   */
  def parse(raw: String): StaleAfter =
    val instant = raw match
      case Date(_)                                              => parseDate(raw)
      case DateTime(date, time, fraction, sign, hours, minutes) =>
        // An instant has nanosecond precision, and RFC 3339 sets no limit on the digits of a fraction.
        val digits = Maybe(fraction).map(_.take(10)).getOrElse("")
        utc(s"${date}T$time${digits}Z").map { local =>
          Maybe(sign) match
            case Absent       => local
            case Present("+") => local - offset(hours, minutes)
            case Present(_)   => local + offset(hours, minutes)
        }
      case _ => Absent
    instant.map(At(_)).getOrElse(Malformed(raw))

  /** The start in UTC of a real calendar date in the form `YYYY-MM-DD`, which is also the form of §9. */
  private[okf] def parseDate(raw: String): Maybe[Instant] =
    raw match
      case Date(date) => utc(s"${date}T00:00:00Z")
      case _          => Absent

  private def utc(text: String): Maybe[Instant] = Instant.parse(text).toMaybe

  private def offset(hours: String, minutes: String): Duration = hours.toInt.hours + minutes.toInt.minutes
