package morphir.langkit.markdown

import kyo.*
import kyo.test.*
import morphir.langkit.markdown.dsl.*
import morphir.langkit.markdown.dsl.given

class CompilerTests extends Test[Any]:

  /**
   * A debug writer that renders an S-expression rather than markup.
   *
   * Deliberately not HTML: it proves the fold visits every node and nests children correctly, without tying the
   * traversal test to any output target.
   */
  private given Compiler[String] with
    def root(children: Chunk[String]): String                 = children.mkString("(doc ", " ", ")")
    def heading(depth: HeadingLevel, children: Chunk[String]) = s"(h${depth.toInt} ${children.mkString(" ")})"
    def paragraph(children: Chunk[String]): String            = s"(p ${children.mkString(" ")})"
    def code(info: FenceInfo, value: String): String          = s"(code:${info.language.getOrElse("-")} $value)"
    def list(ordered: Boolean, start: Maybe[ListStart], children: Chunk[String]): String =
      if ordered then children.mkString(s"(ol:${start.getOrElse(ListStart.One).toInt} ", " ", ")")
      else children.mkString("(ul ", " ", ")")
    def listItem(checked: Maybe[Boolean], children: Chunk[String]): String = s"(li ${children.mkString(" ")})"
    def text(value: String): String                                        = value
    def inlineCode(value: String): String                                  = s"(code-span $value)"
    def emphasis(children: Chunk[String]): String                          = s"(em ${children.mkString(" ")})"
    def strong(children: Chunk[String]): String                            = s"(strong ${children.mkString(" ")})"
    def delete(children: Chunk[String]): String                            = s"(del ${children.mkString(" ")})"
    def link(url: String, title: Maybe[String], children: Chunk[String])   =
      s"(link $url ${title.getOrElse("-")} ${children.mkString(" ")})"
    def image(url: String, title: Maybe[String], alt: String) =
      s"(img $url ${title.getOrElse("-")} $alt)"
    def inlineHtml(value: String): String           = s"(rawhtml $value)"
    def break: String                               = "(br)"
    def html(value: String): String                 = s"(html $value)"
    def blockquote(children: Chunk[String]): String = children.mkString("(quote ", " ", ")")
    def blockSeparator: String                      = "\\n"
    def thematicBreak: String                       = "(hr)"
    def table(align: Chunk[Maybe[ColumnAlignment]], header: String, rows: Chunk[String]): String =
      (Chunk(header) ++ rows).mkString("(table ", " ", ")")
    def tableRow(header: Boolean, children: Chunk[String]): String =
      children.mkString(if header then "(thead-row " else "(tr ", " ", ")")
    def tableCell(alignment: Maybe[ColumnAlignment], header: Boolean, children: Chunk[String]): String =
      val name = alignment.map(_.toString.toLowerCase).getOrElse("-")
      s"(${if header then "th" else "td"}:$name ${children.mkString(" ")})"
    def footnoteReference(identifier: String, number: Int, occurrence: Int): String =
      s"(ref $identifier $number $occurrence)"
    def footnoteItem(
        identifier: String,
        number: Int,
        references: Int,
        blocks: Chunk[String],
        lastParagraph: Maybe[Chunk[String]]
    ): String =
      val last = lastParagraph.map(_.mkString("(last ", " ", ")"))
      s"(note $identifier $number $references${(blocks ++ last.toChunk).map(" " + _).mkString})"
    def footnotes(items: Chunk[String]): String = items.mkString("(notes ", " ", ")")
  end given

  private def prose(value: String): Chunk[MdNode.PhrasingContent] = Chunk(MdNode.Text(value))
  private def item(value: String): MdNode.ListItem = MdNode.ListItem(Chunk(MdNode.Paragraph(prose(value))))

  private def compile(blocks: MdNode.FlowContent*): String =
    Compiler.compile[String](MdNode.Root(Chunk.from(blocks)))

  "Compiler.compile" - {
    "folds an empty document" in
      assert(compile() == "(doc )")
    "folds each block kind in document order" in {
      val actual = compile(
        MdNode.Heading(HeadingLevel.One, prose("Title")),
        MdNode.Paragraph(prose("Body")),
        MdNode.ThematicBreak()
      )
      assert(actual == "(doc (h1 Title) (p Body) (hr))")
    }
    "compiles list items before the list that holds them" in
      assert(compile(MdNode.List(ordered = false, start = Absent, spread = false, Chunk(item("one"), item("two")))) ==
        "(doc (ul (li one) (li two)))")
    "passes the fence info through to the code node" in
      assert(compile(MdNode.Code(FenceInfo.parse("scala"), "x")) == "(doc (code:scala x))")
    "carries no footnotes section when nothing is referenced" in
      assert(compile(p("a"), footnote("x")(p("unused"))) == "(doc (p a))")
    "numbers footnotes in order of first use, and lists only the referenced ones in that order" in
      assert(
        compile(
          p(footnoteRef("b"), footnoteRef("a")),
          footnote("a")(p("A")),
          footnote("unused")(p("U")),
          footnote("b")(p("B"))
        ) == "(doc (p (ref b 1 1) (ref a 2 1)) (notes (note b 1 1 (last B)) (note a 2 1 (last A))))"
      )
    "counts each reference to one footnote" in
      assert(
        compile(p(footnoteRef("a"), footnoteRef("b"), footnoteRef("a")), footnote("a")(), footnote("b")()) ==
          "(doc (p (ref a 1 1) (ref b 2 1) (ref a 1 2)) (notes (note a 1 2) (note b 2 1)))"
      )
    "counts a reference inside a definition where the definition was written" in
      assert(
        compile(
          p(footnoteRef("b")),
          footnote("unused")(p(footnoteRef("a"))),
          footnote("a")(p(footnoteRef("b"))),
          footnote("b")(p(footnoteRef("b")))
        ) == "(doc (p (ref b 1 1)) (notes (note b 1 3 (last (ref b 1 3))) (note a 2 1 (last (ref b 1 2)))))"
      )
    "hands over the closing paragraph apart from the blocks before it, and only a closing paragraph" in {
      assert(compile(p(footnoteRef("a")), footnote("a")(p("one"), hr, p("two"))) ==
        "(doc (p (ref a 1 1)) (notes (note a 1 1 (p one) (hr) (last two))))")
      assert(compile(p(footnoteRef("a")), footnote("a")(p("one"), hr)) ==
        "(doc (p (ref a 1 1)) (notes (note a 1 1 (p one) (hr))))")
    }
    "takes a definition out of the container it was written in" in {
      assert(compile(quote(p("q", footnoteRef("a")), footnote("a")(p("A")))) ==
        "(doc (quote (p q (ref a 1 1))) (notes (note a 1 1 (last A))))")
      assert(compile(ul(li("i", footnoteRef("a"), footnote("a")(p("A"))))) ==
        "(doc (ul (li i (ref a 1 1))) (notes (note a 1 1 (last A))))")
      assert(
        compile(p(footnoteRef("o"), footnoteRef("i")), footnote("o")(p("outer"), footnote("i")(p("inner")))) ==
          "(doc (p (ref o 1 1) (ref i 2 1)) (notes (note o 1 1 (last outer)) (note i 2 1 (last inner))))"
      )
    }
    "names a footnote by its first definition's spelling, however it is referred to" in
      assert(
        compile(
          p(MdNode.FootnoteReference("NOTE", "NOTE"), footnoteRef("note")),
          footnote("Note")(p("first")),
          footnote("note")(p("second"))
        ) == "(doc (p (ref Note 1 1) (ref Note 1 2)) (notes (note Note 1 2 (last first))))"
      )
    "renders a reference that nothing defines as the text it was written as" in
      assert(compile(p("a", footnoteRef("nope"))) == "(doc (p a [^nope]))")
    "carries the heading level rather than flattening it" in
      assert(compile(MdNode.Heading(HeadingLevel.Six, prose("Deep"))) == "(doc (h6 Deep))")
  }
