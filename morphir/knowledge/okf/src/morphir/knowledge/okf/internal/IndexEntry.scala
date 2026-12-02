package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{Bundle, Concept, OkfPath, PathResolution}
import morphir.langkit.markdown.MdNode

/**
 * An entry of an `index.md` (OKF v0.3 §8): an item of a bullet list that starts with a link.
 *
 * @param path
 *   where the link points in the bundle. It is absent for a link that leaves it.
 * @param description
 *   the text after the link without its markup, and without the ` - ` in front of it
 */
private[okf] final case class IndexEntry(path: Maybe[String], description: Maybe[String], line: Maybe[Int])
    derives CanEqual

private[okf] object IndexEntry:

  def of(index: Concept): Chunk[IndexEntry] =
    MarkdownText.descendants(index.body).flatMap {
      case MdNode.List(false, _, _, items, _) => items.flatMap(item => read(index, item).toChunk)
      case _                                  => Chunk.empty
    }

  /** The bundle paths that the entries of the indexes of a bundle point to. */
  def listed(bundle: Bundle): Set[String] =
    val indexes = bundle.index.toChunk ++ bundle.subIndexes
    indexes.flatMap(of).flatMap(_.path.toChunk).toSet

  private def read(index: Concept, item: MdNode.ListItem): Maybe[IndexEntry] =
    item.children.headMaybe match
      case Present(MdNode.Paragraph(children, _)) =>
        children.headMaybe match
          case Present(link: MdNode.Link) =>
            val path = OkfPath.locate(index.path, link.url) match
              case PathResolution.InBundle(path) if OkfPath.pathOf(link.url).nonEmpty => Present(path)
              case _                                                                  => Absent
            val line = link.span.map(span => index.lineOf(span.offset))
            Present(IndexEntry(path, description(MarkdownText.plain(children.drop(1))), line))
          case _ => Absent
      case _ => Absent

  private val Separators: Chunk[String] = Chunk("- ", "— ", "– ", ": ")

  private def description(rest: String): Maybe[String] =
    val text = MarkdownText.words(rest)
    // A separator with nothing after it has no space, because the text is trimmed.
    val described = Maybe.fromOption(Separators.find(separator => s"$text ".startsWith(separator)))
      .map(separator => text.drop(separator.length)).getOrElse(text)
    Maybe(described.trim).filter(_.nonEmpty)
