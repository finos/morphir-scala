package morphir.langkit.markdown

import kyo.*
import kyo.test.*
import morphir.langkit.markdown.internal.Parser

/**
 * Footnotes as cmark-gfm renders them, beyond the three examples its `test/extensions.txt` holds.
 *
 * [[ConformanceTests]] measures those three byte for byte. These pin the requirements they leave out, each expectation
 * following from cmark-gfm's `html.c` and, for what is numbered and listed, `process_footnotes` in its `blocks.c`.
 */
class ScalatagsFootnoteTests extends Test[Any]:

  private def render(source: String): String =
    ScalatagsCompiler.render(
      Parser.parse(source)(using MdProfile.commonmark.withExtension(MdExtension.Footnotes)).getOrThrow
    )

  private def occurrences(text: String, part: String): Int =
    text.split(java.util.regex.Pattern.quote(part), -1).length - 1

  "footnotes in HTML" - {

    "number the referenced definitions and leave out the rest" in {
      val html = render(
        "Revenue grew[^q3]. See also[^nope].\n\n[^q3]: Quarterly report, page 4.\n[^unused]: Never referenced.\n"
      )
      val expected =
        """<p>Revenue grew<sup class="footnote-ref"><a href="#fn-q3" id="fnref-q3" data-footnote-ref>1</a></sup>. """ +
          """See also[^nope].</p>
            |<section class="footnotes" data-footnotes>
            |<ol>
            |<li id="fn-q3">
            |<p>Quarterly report, page 4. <a href="#fnref-q3" class="footnote-backref" data-footnote-backref """.stripMargin +
          """data-footnote-backref-idx="1" aria-label="Back to reference 1">↩</a></p>
            |</li>
            |</ol>
            |</section>
            |""".stripMargin
      assert(html == expected, html)
    }

    "give three references to one label three ids, one number and three back links" in {
      val html = render("a[^x] b[^x] c[^x]\n\n[^x]: note\n")
      Chunk("fnref-x", "fnref-x-2", "fnref-x-3").foreach { id =>
        assert(occurrences(html, s"""id="$id"""") == 1, s"$id in $html")
        assert(occurrences(html, s"""href="#$id"""") == 1, s"link to $id in $html")
      }
      assert(occurrences(html, "data-footnote-ref>1</a>") == 3, html)
    }

    "percent-encode an unsafe label in every id and href" in {
      val html = render("a[^\"><script>]\n\n[^\"><script>]: note\n")
      assert(!html.contains("<script"), html)
      assert(occurrences(html, "%22%3E%3Cscript%3E") == 4, html)
    }

    "escape what percent-encoding leaves in a label" in {
      val html = render("a[^R&D's]\n\n[^R&D's]: note\n")
      assert(occurrences(html, "R&amp;D&#x27;s") == 4, html)
      assert(!html.contains("R&D"), html)
    }

    "link by the definition's spelling, not the reference's" in {
      val html = render("a[^Note]\n\n[^note]: text\n")
      assert(html.contains("""<a href="#fn-note" id="fnref-note" data-footnote-ref>"""), html)
      assert(html.contains("""<a href="#fnref-note" class="footnote-backref""""), html)
      assert(!html.contains("Note"), html)
    }

    "render a footnote that holds nothing as its back link alone" in
      assert(render("a[^e]\n\n[^e]:\n").contains("<li id=\"fn-e\">\n<a href=\"#fnref-e\""))

    "render no section for a document that refers to none" in {
      assert(render("plain\n\n[^x]: note\n") == "<p>plain</p>\n")
      assert(render("[^x]: note\n") == "")
    }

    "take a definition out of a tight list without loosening it" in {
      val html = render("- item[^n]\n  [^n]: note\n- next\n")
      assert(html.startsWith("<ul>\n<li>item<sup"), html)
      assert(html.contains("</sup></li>\n<li>next</li>\n</ul>\n<section"), html)
    }
  }
end ScalatagsFootnoteTests
