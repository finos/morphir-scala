package morphir.langkit.markdown.internal

import kyo.*
import morphir.langkit.markdown.*

/**
 * The single owner of Markdown AST traversal.
 *
 * Walks bottom-up: children compile first, then each node combines them into one `Out`. Every output format reuses this
 * walk by supplying a [[morphir.langkit.markdown.Compiler]] instead of writing its own.
 *
 * Internal on purpose. Callers reach it as `Compiler.compile`, which exports the entry point below, so the traversal
 * can gain node kinds as intent 0021 widens the AST without that being a change to the public surface.
 */
private[markdown] object MarkdownFold:

  def compile[Out](root: MdNode.Root)(using compiler: Compiler[Out]): Out =
    compiler.root(compileBlocks(root.children))

  /** What a block position may hold apart from a footnote definition, which renders nothing where it is written. */
  private type RenderedFlow = MdNode.Paragraph | MdNode.Heading | MdNode.Code | MdNode.Html | MdNode.Blockquote |
    MdNode.List | MdNode.ThematicBreak | MdNode.Table

  /** Every block of a run that renders where it stands, in order. */
  private def compileBlocks[Out](nodes: Chunk[MdNode.FlowContent])(using compiler: Compiler[Out]): Chunk[Out] =
    nodes.collect { case node: RenderedFlow => compileFlow(node) }

  private def compileFlow[Out](node: RenderedFlow)(using compiler: Compiler[Out]): Out =
    node match
      case MdNode.Heading(depth, children, _) => compiler.heading(depth, children.map(compilePhrasing))
      case MdNode.Paragraph(children, _)      => compiler.paragraph(children.map(compilePhrasing))
      // One branch for both source forms: the fence-or-indent distinction is the CST's, and an indented block
      // reaches here with an empty info string, which is what CommonMark renders an info-less fence as.
      case MdNode.Code(info, value, _)                     => compiler.code(info, value)
      case MdNode.Html(value, _)                           => compiler.html(value)
      case MdNode.Blockquote(children, _)                  => compiler.blockquote(compileBlocks(children))
      case list @ MdNode.List(ordered, start, _, items, _) =>
        compiler.list(ordered, start, items.map(item => compiler.listItem(item.checked, compileItem(item, list.tight))))
      case MdNode.ThematicBreak(_)              => compiler.thematicBreak
      case MdNode.Table(align, header, rows, _) =>
        compiler.table(
          align,
          compileRow(header, align, isHeader = true),
          rows.map(row => compileRow(row, align, isHeader = false))
        )

  /** One row's cells, each told its column's alignment and which half of the table it is in. */
  private def compileRow[Out](row: MdNode.TableRow, align: Chunk[Maybe[ColumnAlignment]], isHeader: Boolean)(using
      compiler: Compiler[Out]
  ): Out =
    compiler.tableRow(
      isHeader,
      row.children.zipWithIndex.map { (cell, column) =>
        // The parser pads and truncates every row to the column count, so the index is always in range. The guard is
        // here because a hand-built tree need not have obeyed that, and a writer should not throw on one.
        val alignment = if column < align.size then align(column) else Absent
        compiler.tableCell(alignment, isHeader, cell.children.map(compilePhrasing))
      }
    )

  /**
   * One list item's children, with the newlines CommonMark writes around block-level siblings.
   *
   * Two rules meet here, and neither belongs in a writer. A tight list drops the `p` element from its items' paragraphs
   * -- the element, not the content -- so a tight paragraph contributes its prose directly. And a block-level child is
   * written on its own line, which means a newline before it unless one is already there and a newline after it. That
   * is why `- a` over `  - b` renders `<li>a` then the nested list on the next line, while a loose item's two
   * paragraphs each get a line of their own.
   */
  private def compileItem[Out](item: MdNode.ListItem, tight: Boolean)(using compiler: Compiler[Out]): Chunk[Out] =
    val out              = List.newBuilder[Out]
    var previousWasBlock = false
    item.children.foreach {
      case MdNode.Paragraph(children, _) if tight =>
        out ++= children.map(compilePhrasing)
        previousWasBlock = false
      case _: MdNode.FootnoteDefinition => ()
      case block: RenderedFlow          =>
        if !previousWasBlock then out += compiler.blockSeparator
        out += compileFlow(block)
        out += compiler.blockSeparator
        previousWasBlock = true
    }
    Chunk.from(out.result())

  private def compilePhrasing[Out](node: MdNode.PhrasingContent)(using compiler: Compiler[Out]): Out =
    node match
      case MdNode.Text(value, _)                 => compiler.text(value)
      case MdNode.InlineCode(value, _)           => compiler.inlineCode(value)
      case MdNode.Link(url, title, children, _)  => compiler.link(url, title, children.map(compilePhrasing))
      case MdNode.Image(url, title, alt, _)      => compiler.image(url, title, alt)
      case MdNode.Emphasis(children, _)          => compiler.emphasis(children.map(compilePhrasing))
      case MdNode.Strong(children, _)            => compiler.strong(children.map(compilePhrasing))
      case MdNode.Delete(children, _)            => compiler.delete(children.map(compilePhrasing))
      case MdNode.InlineHtml(value, _)           => compiler.inlineHtml(value)
      case MdNode.Break(_)                       => compiler.break
      case MdNode.FootnoteReference(label, _, _) => compiler.text(s"[^$label]")
end MarkdownFold
