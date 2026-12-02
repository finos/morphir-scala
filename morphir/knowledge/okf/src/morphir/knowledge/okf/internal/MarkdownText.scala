package morphir.knowledge.okf.internal

import kyo.*
import morphir.langkit.markdown.MdNode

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
