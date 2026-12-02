package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{Concept, StaleAfter}
import morphir.langkit.markdown.{HeadingLevel, MdNode}

/**
 * A section of a `log.md`, which starts at a second-level heading (OKF v0.3 §9).
 *
 * @param date
 *   the date of the heading. It is absent when the heading is not a real `YYYY-MM-DD` date.
 */
private[okf] final case class LogSection(heading: String, line: Maybe[Int], date: Maybe[Instant]) derives CanEqual

private[okf] object LogSection:

  def of(log: Concept): Chunk[LogSection] =
    log.body.children.collect { case heading @ MdNode.Heading(HeadingLevel.Two, children, _) =>
      val text = MarkdownText.plain(children).trim
      LogSection(text, heading.span.map(span => log.lineOf(span.offset)), StaleAfter.parseDate(text))
    }
