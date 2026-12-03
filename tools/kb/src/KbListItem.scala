import kyo.*
import morphir.knowledge.okf.Concept
import morphir.langkit.markdown.MdNode

/**
 * Where an item of a list is in a Markdown file, in lines counted from 1.
 *
 * The bounds come from the parser of the checks. An indent does not say enough: a paragraph can continue on a line
 * without one, and an indented line can be another block of the same item, such as a quote.
 *
 * @param paragraphEnd
 *   the last line of the paragraph at the start of the item. It is absent when the item starts with another block.
 */
final case class KbListItem(first: Int, paragraphEnd: Maybe[Int], last: Int)

object KbListItem:

  /** The items of every list of a file, outer ones before those in them. There are none when it does not parse. */
  def in(text: String): Chunk[KbListItem] =
    Concept.parse("index.md", text) match
      case Result.Success(document) => items(document, text, document.body)
      case _                        => Chunk.empty

  private def items(document: Concept, text: String, node: MdNode): Chunk[KbListItem] =
    val own = node match
      case item: MdNode.ListItem =>
        val paragraph = item.children.headMaybe match
          case Present(first: MdNode.Paragraph) => linesOf(document, text, first).map((_, last) => last)
          case _                                => Absent
        linesOf(document, text, item).toChunk.map((first, last) => KbListItem(first, paragraph, last))
      case _ => Chunk.empty
    own ++ node.childNodes.flatMap(items(document, text, _))

  private def linesOf(document: Concept, text: String, node: MdNode): Maybe[(Int, Int)] =
    node.span.map { span =>
      val written = text.substring(span.start, span.end).stripTrailing()
      (document.lineOf(span.start), document.lineOf(span.start + (written.length - 1).max(0)))
    }
