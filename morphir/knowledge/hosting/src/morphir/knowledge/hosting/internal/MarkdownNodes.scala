package morphir.knowledge.hosting.internal

import kyo.*
import morphir.langkit.markdown.MdNode

import scala.annotation.tailrec

/** Finds nodes of a document, where a plan of edits needs their places. */
private[hosting] object MarkdownNodes:

  /** Every node below `root` in document order, and `root` itself first. */
  def descendants(root: MdNode): Chunk[MdNode] =
    @tailrec def loop(rest: List[MdNode], done: List[MdNode]): Chunk[MdNode] =
      rest match
        case Nil          => Chunk.from(done.reverse)
        case node :: tail => loop(node.childNodes.toList ::: tail, node :: done)
    loop(List(root), Nil)

  /** The links, in the order of [[morphir.knowledge.okf.Concept.links]]. */
  def links(body: MdNode.Root): Chunk[MdNode.Link] =
    descendants(body).collect { case link: MdNode.Link => link }

  def firstHeading(body: MdNode.Root): Maybe[MdNode.Heading] =
    descendants(body).collect { case heading: MdNode.Heading => heading }.headMaybe
