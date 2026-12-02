package morphir.langkit.markdown

import kyo.*

/**
 * The differences a parse legitimately introduces, taken off both sides of a structural comparison.
 *
 * Shared by the suites that compare a tree with what a round trip made of it, so that all of them forgive the same
 * three things and no more. [[MdWriterTests]] says why each one is a difference without a change of meaning.
 */
private[markdown] object MdNodeNormalization:

  private def mergedTexts(nodes: Chunk[MdNode]): Chunk[MdNode] =
    val out = scala.collection.mutable.ListBuffer.empty[MdNode]
    nodes.foreach { node =>
      (out.lastOption, normalize(node)) match
        case (Some(MdNode.Text(before, meta)), MdNode.Text(after, _)) =>
          out.remove(out.size - 1)
          out += MdNode.Text(before + after, meta)
        case (_, normalized) => out += normalized
    }
    Chunk.from(out.toList)

  private def flowOf(nodes: Chunk[MdNode.FlowContent]): Chunk[MdNode.FlowContent] =
    mergedTexts(nodes).map(_.asInstanceOf[MdNode.FlowContent])

  private def phrasingOf(nodes: Chunk[MdNode.PhrasingContent]): Chunk[MdNode.PhrasingContent] =
    mergedTexts(nodes).map(_.asInstanceOf[MdNode.PhrasingContent])

  /**
   * A frontmatter value, padded with the trailing newline a parse always hands one back with (see the class doc):
   * `yaml("title: x")`, authored with no trailing newline, and the same value reparsed from what the writer wrote,
   * compare equal after this padding even though only one of them carries the `\n` before it.
   */
  private def normalizeFrontMatter(front: MdNode.FrontMatter): MdNode.FrontMatter = front match
    case MdNode.FrontMatter.Yaml(value, meta) =>
      val raw    = value.unwrap
      val padded = if raw.isEmpty || raw.endsWith("\n") then raw else raw + "\n"
      MdNode.FrontMatter.Yaml(YamlDocText(padded), meta)

  private def normalize(node: MdNode): MdNode = node match
    case MdNode.Root(children, frontmatter, meta) =>
      MdNode.Root(flowOf(children), frontmatter.map(normalizeFrontMatter), meta)
    case MdNode.Paragraph(children, meta)                    => MdNode.Paragraph(phrasingOf(children), meta)
    case MdNode.Heading(depth, children, meta)               => MdNode.Heading(depth, phrasingOf(children), meta)
    case MdNode.Blockquote(children, meta)                   => MdNode.Blockquote(flowOf(children), meta)
    case MdNode.List(ordered, start, spread, children, meta) =>
      MdNode.List(ordered, start, spread, children.map(item => normalize(item).asInstanceOf[MdNode.ListItem]), meta)
    case MdNode.ListItem(children, checked, meta)         => MdNode.ListItem(flowOf(children), checked, meta)
    case MdNode.FootnoteDefinition(label, children, meta) => MdNode.FootnoteDefinition(label, flowOf(children), meta)
    case MdNode.Link(url, title, children, meta)          => MdNode.Link(url, title, phrasingOf(children), meta)
    case MdNode.Emphasis(children, meta)                  => MdNode.Emphasis(phrasingOf(children), meta)
    case MdNode.Strong(children, meta)                    => MdNode.Strong(phrasingOf(children), meta)
    case MdNode.Delete(children, meta)                    => MdNode.Delete(phrasingOf(children), meta)
    case MdNode.Table(align, header, rows, meta)          =>
      MdNode.Table(
        align,
        normalize(header).asInstanceOf[MdNode.TableRow],
        rows.map(row => normalize(row).asInstanceOf[MdNode.TableRow]),
        meta
      )
    case MdNode.TableRow(children, meta) =>
      MdNode.TableRow(children.map(cell => normalize(cell).asInstanceOf[MdNode.TableCell]), meta)
    case MdNode.TableCell(children, meta) => MdNode.TableCell(phrasingOf(children), meta)
    case leaf                             => leaf

  /** `root` without positions, its prose merged and its frontmatter padded: what a round trip is compared on. */
  def normalized(root: MdNode.Root): MdNode = normalize(root.unpositioned)
end MdNodeNormalization
