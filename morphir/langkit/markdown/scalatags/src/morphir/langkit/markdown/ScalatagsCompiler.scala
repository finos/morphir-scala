package morphir.langkit.markdown

import _root_.scalatags.Text.all.*
import kyo.*
import morphir.langkit.markdown.internal.InlineParser

/**
 * Compiles the Markdown AST to HTML that matches the CommonMark fixtures byte for byte.
 *
 * This is the conformance oracle. ScalaTags escapes `&`, `<`, `>` and `"` and leaves `'` literal, which is the spec's
 * rule exactly, and spells void tags `<hr />` as the fixtures do — so no canonicalization pass sits between our output
 * and an expected-HTML comparison. Morphir writes no HTML here: only the node mapping, and the block separators the
 * spec requires.
 *
 * The kyo-ui writer cannot serve this role — it stamps a `data-kyo-path` attribute on every element and has no `em` or
 * `strong` element at all. Both writers fold the same [[morphir.langkit.markdown.Compiler]], which is what keeps their
 * node mappings from drifting apart. See
 * [[https://github.com/finos/morphir-scala/blob/main/kb/bundles/intent/0033-markdown-compilation.md intent 0033]].
 *
 * This ships in its own artifact, `morphir-langkit-markdown-scalatags`, but lands its public type in
 * `morphir.langkit.markdown` alongside the algebra it implements, so a caller imports one package to parse and render.
 * ScalaTags is imported as `_root_.scalatags` to keep that unambiguous.
 */
object ScalatagsCompiler:

  /** The block separator CommonMark requires between sibling blocks. */
  private val newline: Frag = "\n"

  given instance: Compiler[Frag] with

    /**
     * CommonMark puts every block on its own line, and ScalaTags concatenates siblings with no separator, so the
     * newline between blocks is the compiler's job rather than the writer's.
     */
    def root(children: Chunk[Frag]): Frag =
      frag(children.toSeq.flatMap(child => Seq(child, newline))*)

    def heading(depth: HeadingLevel, children: Chunk[Frag]): Frag =
      tag(s"h${depth.toInt}")(frag(children.toSeq*))

    def paragraph(children: Chunk[Frag]): Frag = p(frag(children.toSeq*))

    /**
     * The info string's first bare token becomes `class="language-…"`, and a fence naming no language gets no class at
     * all.
     *
     * `value` is emitted verbatim apart from escaping — no newline is appended. A closed, non-empty fence already
     * carries its trailing newline from the parser, and an empty one must not gain one: spec example 130 expects
     * `<pre><code></code></pre>`.
     */
    def code(info: FenceInfo, value: String): Frag =
      info.language match
        case Present(language) => pre(_root_.scalatags.Text.all.code(cls := s"language-$language")(value))
        case Absent            => pre(_root_.scalatags.Text.all.code(value))

    /**
     * Combines `list`'s already-compiled `listItem` children into `ul` when `!ordered`, or `ol` when `ordered`. HTML
     * omits the `start` attribute when it is absent or `1`, exactly as the two former methods this merges did.
     */
    def list(ordered: Boolean, start: Maybe[ListStart], children: Chunk[Frag]): Frag =
      val body = frag(children.toSeq.flatMap(item => Seq(item, newline))*)
      if !ordered then ul(newline, body)
      else
        start match
          case Present(value) if value != ListStart.One => ol(attr("start") := value.toInt.toString)(newline, body)
          case _                                        => ol(newline, body)

    /**
     * A checked box is Present only for a GFM task list item; `checked` says whether it was ticked.
     *
     * The checkbox is spelled with `raw` rather than the `input` tag: ScalaTags registers `input` as a void element and
     * self-closes it (`<input ... />`), but the fixtures spell it `<input ... type="checkbox">` with no closing slash —
     * attribute order and all — so the literal spelling is the one that matches byte for byte.
     */
    def listItem(checked: Maybe[Boolean], children: Chunk[Frag]): Frag =
      checked match
        case Absent          => li(frag(children.toSeq*))
        case Present(ticked) =>
          val box =
            if ticked then raw("""<input checked="" disabled="" type="checkbox">""")
            else raw("""<input disabled="" type="checkbox">""")
          li(box, " ", frag(children.toSeq*))

    /** ScalaTags escapes a `String` frag on render, which is exactly the spec's rule, so nothing is done here. */
    def text(value: String): Frag = value

    def inlineCode(value: String): Frag = _root_.scalatags.Text.all.code(value)

    def emphasis(children: Chunk[Frag]): Frag = em(frag(children.toSeq*))

    def strong(children: Chunk[Frag]): Frag = _root_.scalatags.Text.all.strong(frag(children.toSeq*))

    def delete(children: Chunk[Frag]): Frag = del(frag(children.toSeq*))

    /** Attribute order follows the fixtures: `href` then `title`, and no `title` attribute at all when absent. */
    def link(url: String, title: Maybe[String], children: Chunk[Frag]): Frag =
      title match
        case Present(value) => a(href := url, scalatags.Text.all.title := value)(frag(children.toSeq*))
        case Absent         => a(href := url)(frag(children.toSeq*))

    def image(url: String, title: Maybe[String], alt: String): Frag =
      title match
        case Present(value) => img(src := url, attr("alt") := alt, scalatags.Text.all.title := value)
        case Absent         => img(src := url, attr("alt") := alt)

    /** `raw` is correct here and in `inlineHtml`, and nowhere else: the content is HTML the document wrote. */
    def html(value: String): Frag = raw(value)

    def inlineHtml(value: String): Frag = raw(value)

    /**
     * ScalaTags spells the element `<br />`, which is what the fixtures expect, and the line ending after it is the
     * writer's to add for the same reason the separators between blocks are: the author's line ending was spent saying
     * that the break was wanted.
     */
    def break: Frag = frag(br, newline)

    /**
     * Every child on its own line, and a newline after the opening tag even when there are none: the fixtures spell an
     * empty quote `<blockquote>\n</blockquote>`.
     */
    def blockquote(children: Chunk[Frag]): Frag =
      _root_.scalatags.Text.all.blockquote(newline, frag(children.toSeq.flatMap(child => Seq(child, newline))*))

    def blockSeparator: Frag = newline

    def thematicBreak: Frag = hr

    /** The attribute name the fixtures use, as a value the cell element can be applied to. Absent adds nothing. */
    private def alignName(alignment: Maybe[ColumnAlignment]): Maybe[String] = alignment match
      case Absent                          => Absent
      case Present(ColumnAlignment.Left)   => Present("left")
      case Present(ColumnAlignment.Right)  => Present("right")
      case Present(ColumnAlignment.Center) => Present("center")

    /**
     * `thead` always; `tbody` only when there are body rows — spec example 205 renders a header-only table with no
     * `tbody` element at all, which is the one place a table's structure depends on its content.
     */
    def table(align: Chunk[Maybe[ColumnAlignment]], header: Frag, rows: Chunk[Frag]): Frag =
      val head = thead(newline, header, newline)
      if rows.isEmpty then _root_.scalatags.Text.all.table(newline, head, newline)
      else
        val body = tbody(newline, frag(rows.toSeq.flatMap(row => Seq(row, newline))*))
        _root_.scalatags.Text.all.table(newline, head, newline, body, newline)

    /**
     * A row is a `tr` in either half of the table, so `header` says nothing here: which of `th` and `td` the cells take
     * is [[tableCell]]'s decision, and it is told the same flag.
     */
    def tableRow(header: Boolean, children: Chunk[Frag]): Frag =
      tr(newline, frag(children.toSeq.flatMap(cell => Seq(cell, newline))*))

    /** Alignment is an `align` attribute, which is what the fixtures spell; no `style` declaration is written. */
    def tableCell(alignment: Maybe[ColumnAlignment], header: Boolean, children: Chunk[Frag]): Frag =
      val element = if header then th else td
      alignName(alignment) match
        case Present(name) => element(attr("align") := name)(frag(children.toSeq*))
        case Absent        => element(frag(children.toSeq*))

    /**
     * The markup below is cmark-gfm's `html.c`, attribute for attribute. Opening tags are spelled with `raw` because
     * `data-footnote-ref` and its kin are written with no value, and ScalaTags gives every attribute one.
     */
    def footnoteReference(identifier: String, number: Int, occurrence: Int): Frag =
      val name = footnoteName(identifier)
      sup(cls := "footnote-ref")(
        raw(s"""<a href="#fn-$name" id="fnref-${nth(name, occurrence)}" data-footnote-ref>"""),
        number.toString,
        raw("</a>")
      )

    /**
     * Back links follow the closing paragraph's own text inside its `p`, and stand on a line of their own when the
     * footnote does not end in a paragraph.
     */
    def footnoteItem(
        identifier: String,
        number: Int,
        references: Int,
        blocks: Chunk[Frag],
        lastParagraph: Maybe[Chunk[Frag]]
    ): Frag =
      val name = footnoteName(identifier)
      val back = frag((1 to references).flatMap(occurrence => Seq[Frag](" ", backLink(name, number, occurrence))).tail*)
      val ending = lastParagraph match
        case Present(content) => p(frag(content.toSeq*), " ", back)
        case Absent           => back
      frag(
        raw(s"""<li id="fn-$name">"""),
        newline,
        frag(blocks.toSeq.flatMap(block => Seq(block, newline))*),
        ending,
        newline,
        raw("</li>")
      )

    /** The link back to one reference. From the second on it says which one, in its text as well as its label. */
    private def backLink(name: String, number: Int, occurrence: Int): Frag =
      val index = nth(number.toString, occurrence)
      frag(
        raw(
          s"""<a href="#fnref-${nth(name, occurrence)}" class="footnote-backref" data-footnote-backref """ +
            s"""data-footnote-backref-idx="$index" aria-label="Back to reference $index">"""
        ),
        "↩",
        if occurrence == 1 then frag() else sup(cls := "footnote-ref")(occurrence.toString),
        raw("</a>")
      )

    def footnotes(items: Chunk[Frag]): Frag =
      frag(
        raw("""<section class="footnotes" data-footnotes>"""),
        newline,
        ol(newline, frag(items.toSeq.flatMap(item => Seq(item, newline))*)),
        newline,
        raw("</section>")
      )

    /** What tells the second use of a name from the first: a suffix, which the first goes without. */
    private def nth(name: String, occurrence: Int): String = if occurrence == 1 then name else s"$name-$occurrence"

    /**
     * A label as an attribute holds it: percent-encoded, then escaped, which is cmark-gfm's `houdini_escape_href`.
     *
     * The encoding leaves `&` and `'` alone, and a label goes into a tag this writer spells itself, so nothing after
     * this would escape them.
     */
    private def footnoteName(identifier: String): String =
      InlineParser.normalizeUriOf(identifier).replace("&", "&amp;").replace("'", "&#x27;")
  end instance

  /** Compile a document to the HTML the CommonMark fixtures expect. */
  def render(root: MdNode.Root): String =
    Compiler.compile[Frag](root)(using instance).render
end ScalatagsCompiler
