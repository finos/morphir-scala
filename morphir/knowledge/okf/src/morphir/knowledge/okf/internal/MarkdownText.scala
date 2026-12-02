package morphir.knowledge.okf.internal

import kyo.*
import morphir.langkit.markdown.{MD, MdNode, MdProfile}

import scala.annotation.tailrec

private[okf] object MarkdownText:

  /** Every node below `root` in document order, and `root` itself first. */
  def descendants(root: MdNode): Chunk[MdNode] =
    @tailrec def loop(rest: List[MdNode], done: List[MdNode]): Chunk[MdNode] =
      rest match
        case Nil          => Chunk.from(done.reverse)
        case node :: tail => loop(node.childNodes.toList ::: tail, node :: done)
    loop(List(root), Nil)

  /** The text of inline content without its markup. An image gives its description, and a line break gives a space. */
  def plain(nodes: Chunk[MdNode]): String =
    nodes.flatMap(descendants).map {
      case MdNode.Image(_, _, alt, _) => alt
      case MdNode.Break(_)            => " "
      case MdNode.InlineHtml(_, _)    => ""
      case node                       => node.literal.getOrElse("")
    }.mkString

  /** The text of a one-paragraph Markdown source without its markup, such as a `description`. */
  def plainOf(source: String): String =
    // The word in front keeps the parser from reading a list, a heading or a quote.
    MD.parser.parse(s"x ${words(source)}")(using MdProfile.commonmark) match
      case Result.Success(document) => plain(document.children).stripPrefix("x").trim
      case _                        => source

  /** The text of every heading of a body, in document order. */
  def headings(body: MdNode.Root): Chunk[String] =
    descendants(body).collect { case MdNode.Heading(_, children, _) => plain(children).trim }

  /** The words of a text with one space between them. */
  def words(text: String): String = text.split("\\s+").filter(_.nonEmpty).mkString(" ")
