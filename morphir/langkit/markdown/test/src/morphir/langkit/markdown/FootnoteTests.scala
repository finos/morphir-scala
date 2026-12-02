package morphir.langkit.markdown

import kyo.*
import kyo.test.*
import morphir.langkit.markdown.dsl.*
import morphir.langkit.markdown.dsl.given
import morphir.langkit.markdown.internal.Parser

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

    "stays where it was written" in
      reads("one\n\n[^a]: x\n\ntwo\n", doc(p("one"), footnote("a")(p("x")), p("two")))

    "needs a label with no whitespace in it" in {
      reads("[^]: two words\n", doc(p("[^]: two words")))
      reads("[^a b]: two words\n", doc(p("[^a b]: two words")))
      // Not a footnote, so the line is what it is without the extension.
      reads("[^a b]\n\n[^a b]: /x\n", doc(p(a("/x")("^a b"))))
    }
  }

end FootnoteTests
