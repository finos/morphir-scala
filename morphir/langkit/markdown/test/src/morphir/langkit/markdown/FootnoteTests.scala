package morphir.langkit.markdown

import kyo.*
import kyo.test.*
import morphir.langkit.core.Span
import morphir.langkit.core.scanner.ScanBudget
import morphir.langkit.markdown.dsl.*
import morphir.langkit.markdown.dsl.given
import morphir.langkit.markdown.internal.{Cst, CstParser, Lower, MdWriter, Parser}

/**
 * Footnotes: `[^label]` references and the `[^label]: …` definitions they resolve to.
 *
 * No specification defines them, so cmark-gfm is the reference. The expectations that go beyond its three published
 * examples — a definition interrupting a paragraph, a table and a lazy line; a shortcut link winning over a reference —
 * were checked against what its source does.
 */
class FootnoteTests extends Test[Any]:

  import MdNodeNormalization.normalized

  private val footnotes: MdProfile = MdProfile.commonmark.withExtension(MdExtension.Footnotes)

  private val runningExample =
    "Revenue grew[^q3]. See also[^nope].\n\n[^q3]: Quarterly report, page 4.\n[^unused]: Never referenced.\n"

  private def oneLine(text: String): String = text.replace("\n", "\\n").replace("\t", "\\t")

  private def parsed(source: String)(using MdProfile): MdNode.Root = Parser.parse(source).getOrThrow

  private def reads(source: String, expected: MdNode.Root)(using AssertScope): Unit =
    given MdProfile = footnotes
    val actual      = normalized(parsed(source))
    assert(
      actual == normalized(expected),
      s"${oneLine(source)}\n  read     $actual\n  expected ${normalized(expected)}"
    )

  "extension" - {

    "off: the running example reads as it did before footnotes" in {
      val root = parsed(runningExample)(using MdProfile.commonmark)
      assert(normalized(root) == normalized(doc(
        p("Revenue grew[^q3]. See also[^nope]."),
        p("[^q3]: Quarterly report, page 4.\n[^unused]: Never referenced.")
      )))
    }

    "off: `[^a]: /x` is a link reference definition, under CommonMark and under GFM" in
      Chunk(MdProfile.commonmark, MdProfile.gfm).foreach { profile =>
        val root = parsed("see [^a]\n\n[^a]: /x\n")(using profile)
        assert(normalized(root) == normalized(doc(p("see ", a("/x")("^a")))), s"under $profile")
      }

    "off: a tab behind what would be a marker stays a tab" in {
      val root = parsed("[^t]:\tafter - tab\n")(using MdProfile.commonmark)
      assert(normalized(root) == normalized(doc(p("[^t]:\tafter - tab"))))
    }
  }

  "a definition" - {

    "on one line holds one paragraph" in
      reads("[^q3]: Quarterly report, page 4.\n", doc(footnote("q3")(p("Quarterly report, page 4."))))

    "holds every following line indented four columns, as blocks" in
      reads("[^m]:\n    > quoted\n\n    text\n", doc(footnote("m")(quote(p("quoted")), p("text"))))

    "holds indented code when the next line is indented eight columns" in
      reads("[^n]:\n        code\n", doc(footnote("n")(codeBlock("code\n"))))

    "spends all the whitespace after its marker, so its first line is never code" in
      reads("[^n]:       no code here\n", doc(footnote("n")(p("no code here"))))

    "opens a block on its own line" in {
      reads("[^q]: > quoted\n", doc(footnote("q")(quote(p("quoted")))))
      reads("[^l]: - a\n    - b\n", doc(footnote("l")(ul(li("a"), li("b")))))
      reads("[^h]: # heading\n", doc(footnote("h")(h1("heading"))))
    }

    "may be indented three columns, and four make it code" in {
      reads("   [^a]: x\n", doc(footnote("a")(p("x"))))
      reads("    [^a]: x\n", doc(codeBlock("[^a]: x\n")))
    }

    "measures tabs in columns" in {
      reads("[^t]:\t\tafter\n\tcontinued\n\n\tnew\n", doc(footnote("t")(p("after\ncontinued"), p("new"))))
      reads("[^t]:\t-\titem\n", doc(footnote("t")(ul(li("item")))))
    }

    "may hold nothing" in
      reads("[^e]:\n\nafter\n", doc(footnote("e")(), p("after")))

    "ends at a line that is not indented once a blank line has passed" in
      reads("[^a]: one\n\nafter\n", doc(footnote("a")(p("one")), p("after")))

    "takes a lazy continuation line of its paragraph" in
      reads("[^a]: one\nlazy\n", doc(footnote("a")(p("one\nlazy"))))

    "holds a paragraph across a blank line of spaces, as any other container does" in
      reads("[^a]: one\n  \n    two\n", doc(footnote("a")(p("one"), p("two"))))

    "interrupts a paragraph, another definition's paragraph and a table" in {
      reads("para\n[^a]: x\n", doc(p("para"), footnote("a")(p("x"))))
      reads("[^a]: x\n[^b]: y\n", doc(footnote("a")(p("x")), footnote("b")(p("y"))))
      given MdProfile = footnotes.withExtension(MdExtension.Tables)
      val root        = parsed("| a |\n|---|\n| b |\n[^p]: x\n")
      assert(root.children.map(_.getClass) == Chunk(classOf[MdNode.Table], classOf[MdNode.FootnoteDefinition]))
    }

    "inside a list item and a block quote belongs to them" in {
      reads("- item\n  [^n]: in list\n", doc(ul(li("item", footnote("n")(p("in list"))))))
      reads("> quote\n> [^n]: in quote\n", doc(quote(p("quote"), footnote("n")(p("in quote")))))
      reads("> quote\n[^n]: after\n", doc(quote(p("quote")), footnote("n")(p("after"))))
    }

    "holds another definition" in
      reads(
        "[^o]: outer\n\n    [^i]: inner\n\n    tail\n",
        doc(footnote("o")(p("outer"), footnote("i")(p("inner")), p("tail")))
      )

    "opens a container of its own behind another container's marker on one line" in {
      reads("[^b]: [^a]: > q\n", doc(footnote("b")(footnote("a")(quote(p("q"))))))
      reads("- [^n]: - x\n", doc(ul(li(footnote("n")(ul(li("x")))))))
      reads("> [^n]: > x\n", doc(quote(footnote("n")(quote(p("x"))))))
    }

    "stays where it was written" in
      reads("one\n\n[^a]: x\n\ntwo\n", doc(p("one"), footnote("a")(p("x")), p("two")))

    "needs a label with no whitespace in it" in {
      reads("[^]: two words\n", doc(p("[^]: two words")))
      reads("[^a b]: two words\n", doc(p("[^a b]: two words")))
      // Not a footnote, so the line is what it is without the extension.
      reads("[^a b]\n\n[^a b]: /x\n", doc(p(a("/x")("^a b"))))
    }
  }

  "a reference" - {

    "resolves to a definition before or after it" in {
      reads("see[^q3]\n\n[^q3]: x\n", doc(p("see", footnoteRef("q3")), footnote("q3")(p("x"))))
      reads("[^q3]: x\n\nsee[^q3]\n", doc(footnote("q3")(p("x")), p("see", footnoteRef("q3"))))
    }

    "with no definition is text" in {
      reads("see[^nope]\n", doc(p("see[^nope]")))
      reads("see[^nope]\n\n[^q3]: x\n", doc(p("see[^nope]"), footnote("q3")(p("x"))))
    }

    "matches without regard to case, and keeps both spellings" in
      reads(
        "see[^Note]\n\n[^note]: x\n",
        doc(p("see", MdNode.FootnoteReference("Note", "note")), footnote("note")(p("x")))
      )

    "answers to the first of two definitions with one label" in
      reads(
        "[^a] [^A]\n\n[^A]: first\n\n[^a]: second\n",
        doc(
          p(MdNode.FootnoteReference("a", "A"), " ", MdNode.FootnoteReference("A", "A")),
          footnote("A")(p("first")),
          footnote("a")(p("second"))
        )
      )

    "matches with whitespace trimmed" in
      reads("[^ a]\n\n[^a]: x\n", doc(p(MdNode.FootnoteReference(" a", "a")), footnote("a")(p("x"))))

    "reads its label raw" in
      reads(
        "[^*b*] [^\\d]\n\n[^*b*]: x\n[^\\d]: y\n",
        doc(p(footnoteRef("*b*"), " ", footnoteRef("\\d")), footnote("*b*")(p("x")), footnote("\\d")(p("y")))
      )

    "stands inside link text, emphasis, a heading and a definition" in {
      reads("[see [^a] x](/u)\n\n[^a]: x\n", doc(p(a("/u")("see ", footnoteRef("a"), " x")), footnote("a")(p("x"))))
      reads("*em [^a]*\n\n[^a]: x\n", doc(p(em("em ", footnoteRef("a"))), footnote("a")(p("x"))))
      reads("# H [^a]\n\n[^a]: x\n", doc(h1("H ", footnoteRef("a")), footnote("a")(p("x"))))
      reads("[^a]: see [^a]\n", doc(footnote("a")(p("see ", footnoteRef("a")))))
    }

    "is not read in a code span or behind an escape" in
      reads("`[^a]` \\[^a]\n\n[^a]: x\n", doc(p(code("[^a]"), " [^a]"), footnote("a")(p("x"))))

    "behind a `!` leaves the `!` alone" in
      reads("text![^a]\n\n[^a]: x\n", doc(p("text!", footnoteRef("a")), footnote("a")(p("x"))))

    "in an image's alt text contributes nothing" in
      reads("![alt [^a]](/i)\n\n[^a]: x\n", doc(p(img("/i", "alt ")), footnote("a")(p("x"))))

    "has the span of its brackets" in {
      given MdProfile = footnotes
      val root        = parsed("ab[^q3] c\n\n[^q3]: x\n")
      val reference   = root.children.head.childNodes.collect { case node: MdNode.FootnoteReference => node }.head
      assert(reference.span == Present(Span(2, 5)))
      assert(root.children(1).span == Present(Span(11, 8)))
    }
  }

  "a link" - {

    "written inline wins over a reference" in
      reads("[^note](/target)\n\n[^note]: x\n", doc(p(a("/target")("^note")), footnote("note")(p("x"))))

    "by full reference wins over a footnote reference" in
      reads("[^note][ref]\n\n[ref]: /x\n\n[^note]: x\n", doc(p(a("/x")("^note")), footnote("note")(p("x"))))

    "by full or collapsed reference that nothing defines leaves the footnote reference" in {
      reads("[^a][nope]\n\n[^a]: x\n", doc(p(footnoteRef("a"), "[nope]"), footnote("a")(p("x"))))
      reads("[^a][]\n\n[^a]: x\n", doc(p(footnoteRef("a"), "[]"), footnote("a")(p("x"))))
    }

    // `[^a ]: /x` is no footnote definition, for the space, and its label still normalizes to `^a`. cmark-gfm looks a
    // shortcut up among the link definitions before it considers a footnote, so the link wins.
    "by shortcut reference wins over a footnote reference" in
      reads("[^a]\n\n[^a ]: /x\n\n[^a]: note\n", doc(p(a("/x")("^a")), footnote("a")(p("note"))))
  }

  /** Every shape above, and the awkward ones: CRLF, tabs, nesting, a table cell, a label that looks like markup. */
  private val corpus: Chunk[String] = Chunk(
    runningExample,
    "[^q3]: Quarterly report, page 4.\n",
    "[^m]:\n    > quoted\n\n    text\n",
    "[^n]:\n        code\n",
    "[^n]:       no code here\n",
    "[^q]: > quoted\n    > again\n",
    "[^l]: - a\n    - b\n\n      c\n",
    "[^t]:\t\tafter\n\tcontinued\n\n\tnew\n",
    "[^t]:\t-\titem\n",
    "[^e]:\n\nafter\n",
    "[^e]:   \nlazy or not\n",
    "[^e]:",
    "[^a]: one\nlazy [^a]\n",
    "[^a]: one\n  \n    two\n",
    "para [^a]\n[^a]: x\n",
    "- item [^n]\n  [^n]: in list\n- next\n",
    "- item\n\n  [^n]: in list\n\n      more\n\n- next [^n]\n",
    "> quote [^n]\n> [^n]: in quote\n>\n>     more\n\nafter\n",
    "> quote\n[^n]: after [^n]\n",
    "> - deep\n>   [^n]: x\n>\n>       y [^n]\n",
    "x [^o] [^i]\n\n[^o]: outer\n\n    [^i]: inner\n\n    tail\n",
    "see[^Note] [^ note]\n\n[^note]: x\n",
    "> split [^\n> a]\n\n[^a]: x\n",
    "[^*b*] [^\\d]\n\n[^*b*]: x\n[^\\d]: y\n",
    "Hello[^\"><script>alert(1)</script>]\n\n[^\"><script>alert(1)</script>]: pwned\n",
    "[see [^a] x](/u) ![alt [^a]](/i) *em [^a]* text![^a]\n\n[^a]: x\n",
    "# H [^a]\n\nS [^a]\n===\n\n[^a]: x\n",
    "[^note](/target) [^note][ref] [^note][nope] [^note][]\n\n[ref]: /x\n\n[^note]: x\n",
    "[^a]\n\n[^a ]: /x\n\n[^a]: note\n",
    "[^a]\\(x) [^a]\\: y\n\n[^a]: x\n",
    "| a | b |\n|---|---|\n| x[^p] | [^a\\|b] |\n[^p]: in table\n[^a|b]: pipe\n",
    "[^a] [^b]\n\n[^b]: [^a]: > q\n",
    "- [^n]: - x\n      - y\n\n[^n]\n",
    "> [^n]: > x\n>\n>     > y\n\n[^n]\n",
    "[^c]: ```scala\n    val x = 1\n\n    val y = 2\n    ```\n",
    "[^h]:\n      <div>\n      x\n    </div>\n",
    "one [^w]\r\n\r\n[^w]: first\r\n\r\n    second\r\n        \r\n        code\r\n"
  )

  private def withEveryInput(check: String => MdProfile ?=> Unit): Unit =
    Chunk(footnotes, MdProfile.gfm.withExtension(MdExtension.Footnotes)).foreach(profile =>
      corpus.foreach(source => check(source)(using profile))
    )

  "the CST" - {

    "prints every input back byte for byte, and tiles it" in
      withEveryInput { source =>
        val document = CstParser.parse(source)
        assert(Cst.print(document) == source, s"${oneLine(source)} printed as ${oneLine(Cst.print(document))}")
        val errors = Cst.tilingErrors(document, source.length)
        assert(errors.isEmpty, s"${oneLine(source)} violates tiling: ${errors.mkString("; ")}")
      }

    "holds a definition and a reference with their labels and spans" in {
      given MdProfile                             = footnotes
      val source                                  = "see[^Q3]\n\n[^q3]: x\n"
      def walk(node: MdCstNode): Chunk[MdCstNode] = node +: node.childNodes.flatMap(walk)
      val nodes                                   = walk(CstParser.parse(source))
      val reference                               = nodes.collect { case n: MdCstNode.FootnoteReference => n }
      val definition                              = nodes.collect { case n: MdCstNode.FootnoteDefinition => n }
      assert(reference.map(n => (n.label, n.span)) == Chunk(("Q3", Span(3, 5))))
      assert(definition.map(n => (n.label, n.span)) == Chunk(("q3", Span(10, 8))))
      assert(reference.head.childNodes == Chunk(
        MdCstNode.Token("[^", Span(3, 2)),
        MdCstNode.Text("Q3", Span(5, 2)),
        MdCstNode.Token("]", Span(7, 1))
      ))
      assert(definition.head.childNodes.head == MdCstNode.Token("[^q3]: ", Span(10, 7)))
    }
  }

  "the two routes to the AST" - {

    "agree: the block loop's own tree is the lowered one" in
      withEveryInput { source =>
        val lowered = parsed(source)
        val looped  = Parser.parseWithMetrics(source, ScanBudget.default, summon[MdProfile]).getOrThrow._1
        // Tag filtering happens in lowering alone, so no input here holds a tag outside a footnote label.
        assert(
          normalized(looped) == normalized(lowered),
          s"${oneLine(source)}\n  looped  ${normalized(looped)}\n  lowered ${normalized(lowered)}"
        )
      }
  }

  "the Markdown writer" - {

    "writes every input so that it reads back as the same tree" in {
      given MdStyle = MdStyle()
      withEveryInput { source =>
        val tree    = parsed(source)
        val written = MdWriter.write(tree)
        assert(
          normalized(parsed(written)) == normalized(tree),
          s"${oneLine(source)}\n  written  ${oneLine(written)}\n  reparsed ${normalized(parsed(written))}" +
            s"\n  wrote    ${normalized(tree)}"
        )
        assert(normalized(Lower.lower(MdWriter.raise(tree))) == normalized(tree), s"raised ${oneLine(written)}")
      }
    }

    "writes definitions back where they were, with the author's labels" in {
      given MdStyle   = MdStyle()
      given MdProfile = footnotes
      assert(MdWriter.write(parsed("see[^Note]\n\n[^note]: one\n\n    two\n\nafter\n")) ==
        "see[^Note]\n\n[^note]: one\n\n    two\n\nafter\n")
    }

    "keeps text behind a reference from making a link or a definition of it" in {
      given MdStyle   = MdStyle()
      given MdProfile = footnotes
      val tree        = doc(p(footnoteRef("a"), "(x)"), p(footnoteRef("a"), ": y"), footnote("a")(p("note")))
      val written     = MdWriter.write(tree)
      assert(written == "[^a]\\(x)\n\n[^a]\\: y\n\n[^a]: note\n", oneLine(written))
      assert(normalized(parsed(written)) == normalized(tree))
    }

    "starts a body that opens with a space on the next line" in {
      given MdStyle   = MdStyle()
      given MdProfile = footnotes
      val tree        = doc(footnote("h")(htmlBlock("  <div>\n</div>")))
      val written     = MdWriter.write(tree)
      assert(written == "[^h]:\n      <div>\n    </div>\n", oneLine(written))
      assert(normalized(parsed(written)) == normalized(tree))
    }
  }
end FootnoteTests
