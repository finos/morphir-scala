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
    new MarkdownFold[Out](definedFootnotes(root)).compileRoot(root)

  /** What a block position may hold apart from a footnote definition, which renders nothing where it is written. */
  private type RenderedFlow = MdNode.Paragraph | MdNode.Heading | MdNode.Code | MdNode.Html | MdNode.Blockquote |
    MdNode.List | MdNode.ThematicBreak | MdNode.Table

  /**
   * A referenced footnote's compiled content, split the way [[morphir.langkit.markdown.Compiler.footnoteItem]] asks.
   */
  private final case class FootnoteBody[Out](blocks: Chunk[Out], lastParagraph: Maybe[Chunk[Out]])

  /**
   * Every footnote label the document defines, as its first definition spells it, keyed by normalized label.
   *
   * Collected before anything compiles because a reference may come before its definition, and one that nothing defines
   * is not a footnote. A definition is a block, so this looks at blocks alone and costs a document without any next to
   * nothing.
   */
  private def definedFootnotes(root: MdNode.Root): Map[String, String] =
    def walk(found: Map[String, String], node: MdNode.FlowContent): Map[String, String] = node match
      case MdNode.Blockquote(children, _)                => children.foldLeft(found)(walk)
      case MdNode.List(_, _, _, items, _)                => items.flatMap(_.children).foldLeft(found)(walk)
      case MdNode.FootnoteDefinition(label, children, _) =>
        val key = InlineParser.normalizeLabel(label)
        children.foldLeft(if found.contains(key) then found else found.updated(key, label))(walk)
      case _ => found
    root.children.foldLeft(Map.empty[String, String])(walk)
end MarkdownFold

/**
 * One document's walk.
 *
 * A class rather than a set of functions because numbering footnotes takes state that every step of the walk may touch:
 * a reference can stand in any prose, and its number is how many footnotes were first used before it in document order.
 * Threading that through every method would put it in the signature of each node kind that has nothing to do with it.
 * The state is private, starts empty for each document, and is gone when the walk returns.
 *
 * Document order is cmark-gfm's order, and it includes definitions: a reference inside one counts where the definition
 * was written. So a definition compiles where the walk meets it, and only its *result* is held back for the section at
 * the end.
 *
 * @param defined
 *   see [[MarkdownFold.definedFootnotes]]
 */
private final class MarkdownFold[Out](defined: Map[String, String])(using compiler: Compiler[Out]):

  import MarkdownFold.{FootnoteBody, RenderedFlow}

  /** How often each footnote has been referred to, by normalized label. Insertion order is order of first use. */
  private val references = scala.collection.mutable.LinkedHashMap.empty[String, Int]

  /** The number of each footnote in `references`. */
  private val numbers = scala.collection.mutable.Map.empty[String, Int]

  /** What each definition compiled to, by normalized label. */
  private val bodies = scala.collection.mutable.Map.empty[String, FootnoteBody[Out]]

  def compileRoot(root: MdNode.Root): Out =
    val blocks = compileBlocks(root.children)
    compiler.root(if references.isEmpty then blocks else blocks :+ compiler.footnotes(footnoteItems))

  private def footnoteItems: Chunk[Out] =
    Chunk.from(references.iterator.map { (key, count) =>
      val body = bodies(key)
      compiler.footnoteItem(defined(key), numbers(key), count, body.blocks, body.lastParagraph)
    })

  /** A reference, numbered; or the text it was written as, when nothing defines it, which no parse produces. */
  private def compileReference(reference: MdNode.FootnoteReference): Out =
    val key = InlineParser.normalizeLabel(reference.identifier)
    defined.get(key) match
      case None        => compiler.text(s"[^${reference.label}]")
      case Some(label) =>
        val occurrence = references.getOrElse(key, 0) + 1
        references(key) = occurrence
        compiler.footnoteReference(label, numbers.getOrElseUpdate(key, references.size), occurrence)

  /**
   * Compile a definition's content and keep it for the end. The first definition of a label is the one that counts.
   *
   * A nested definition is not part of the content, so the closing paragraph is the last block that is not one.
   * Whatever stands behind it can only be more definitions, and those still have to be walked.
   */
  private def compileDefinition(definition: MdNode.FootnoteDefinition): Unit =
    val children = definition.children
    val last     = children.lastIndexWhere(!_.isInstanceOf[MdNode.FootnoteDefinition])
    val body     = (if last < 0 then Absent else Present(children(last))) match
      case Present(MdNode.Paragraph(content, _)) =>
        val blocks    = compileBlocks(children.take(last))
        val paragraph = content.map(compilePhrasing)
        val _         = compileBlocks(children.drop(last + 1))
        FootnoteBody(blocks, Present(paragraph))
      case _ => FootnoteBody(compileBlocks(children), Absent)
    val _ = bodies.getOrElseUpdate(InlineParser.normalizeLabel(definition.label), body)

  /** Every block of a run that renders where it stands, in order. A definition is walked, and renders nothing here. */
  private def compileBlocks(nodes: Chunk[MdNode.FlowContent]): Chunk[Out] =
    val out = Chunk.newBuilder[Out]
    nodes.foreach {
      case definition: MdNode.FootnoteDefinition => compileDefinition(definition)
      case node: RenderedFlow                    => out.addOne(compileFlow(node))
    }
    out.result()

  private def compileFlow(node: RenderedFlow): Out =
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
  private def compileRow(row: MdNode.TableRow, align: Chunk[Maybe[ColumnAlignment]], isHeader: Boolean): Out =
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
  private def compileItem(item: MdNode.ListItem, tight: Boolean): Chunk[Out] =
    val out              = List.newBuilder[Out]
    var previousWasBlock = false
    item.children.foreach {
      case MdNode.Paragraph(children, _) if tight =>
        out ++= children.map(compilePhrasing)
        previousWasBlock = false
      case definition: MdNode.FootnoteDefinition => compileDefinition(definition)
      case block: RenderedFlow                   =>
        if !previousWasBlock then out += compiler.blockSeparator
        out += compileFlow(block)
        out += compiler.blockSeparator
        previousWasBlock = true
    }
    Chunk.from(out.result())

  private def compilePhrasing(node: MdNode.PhrasingContent): Out =
    node match
      case MdNode.Text(value, _)                => compiler.text(value)
      case MdNode.InlineCode(value, _)          => compiler.inlineCode(value)
      case MdNode.Link(url, title, children, _) => compiler.link(url, title, children.map(compilePhrasing))
      case MdNode.Image(url, title, alt, _)     => compiler.image(url, title, alt)
      case MdNode.Emphasis(children, _)         => compiler.emphasis(children.map(compilePhrasing))
      case MdNode.Strong(children, _)           => compiler.strong(children.map(compilePhrasing))
      case MdNode.Delete(children, _)           => compiler.delete(children.map(compilePhrasing))
      case MdNode.InlineHtml(value, _)          => compiler.inlineHtml(value)
      case MdNode.Break(_)                      => compiler.break
      case reference: MdNode.FootnoteReference  => compileReference(reference)
end MarkdownFold
