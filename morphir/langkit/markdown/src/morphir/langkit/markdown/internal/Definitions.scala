package morphir.langkit.markdown.internal

import kyo.*

/** A link reference definition: what a `[label]: destination "title"` line contributes. */
private[markdown] final case class LinkDefinition(destination: String, title: Maybe[String])

/**
 * Everything a document defines that its prose may refer to, keyed by normalized label.
 *
 * `footnotes` maps to the label as the definition spells it, because that is what a reference has to carry: the two
 * match case-insensitively, and a renderer needs one spelling for both ends of the link.
 *
 * Definitions may follow their uses, so this is complete only once the whole document has been read, which is why no
 * prose is parsed before then.
 */
private[markdown] final case class Definitions(links: Map[String, LinkDefinition], footnotes: Map[String, String]):

  /** The link definition `label` names. */
  def linkNamed(label: String): Maybe[LinkDefinition] =
    Maybe.fromOption(links.get(InlineParser.normalizeLabel(label)))

  /** How the footnote definition `label` names spells its own label. */
  def footnoteNamed(label: String): Maybe[String] =
    if footnotes.isEmpty then Absent else Maybe.fromOption(footnotes.get(InlineParser.normalizeLabel(label)))

private[markdown] object Definitions:
  val empty: Definitions = Definitions(Map.empty, Map.empty)

/** Collects [[Definitions]] in document order. The first definition of a label wins, which is what the spec says. */
private[markdown] final class DefinitionCollector:
  private val links     = scala.collection.mutable.Map.empty[String, LinkDefinition]
  private val footnotes = scala.collection.mutable.Map.empty[String, String]

  def recordLink(label: String, definition: LinkDefinition): Unit =
    val _ = links.getOrElseUpdate(InlineParser.normalizeLabel(label), definition)

  def recordFootnote(label: String): Unit =
    val _ = footnotes.getOrElseUpdate(InlineParser.normalizeLabel(label), label)

  def result: Definitions = Definitions(links.toMap, footnotes.toMap)

/**
 * The `[^label]:` that opens a footnote definition.
 *
 * The grammar is cmark-gfm's `_scan_footnote_definition`: a label is one or more characters, none of them a `]`,
 * whitespace or NUL. Nothing is escaped inside one, so the first `]` is always the end of it.
 */
private[markdown] object FootnoteMarker:

  /** Where the marker opening at `from` ends, just past its colon. */
  def endOf(text: String, from: Int): Maybe[Int] =
    if !text.startsWith("[^", from) then Absent
    else
      @annotation.tailrec
      def labelEnd(index: Int): Int =
        if index < text.length && isLabelCharacter(text.charAt(index)) then labelEnd(index + 1) else index
      val close = labelEnd(from + 2)
      if close > from + 2 && text.startsWith("]:", close) then Present(close + 2) else Absent

  /** The label of a marker that [[endOf]] found between `from` and `end`. */
  def labelOf(text: String, from: Int, end: Int): String = text.substring(from + 2, end - 2)

  private def isLabelCharacter(char: Char): Boolean = char match
    case ']' | ' ' | '\t' | '\r' | '\n' | '\u0000' => false
    case _                                         => true
