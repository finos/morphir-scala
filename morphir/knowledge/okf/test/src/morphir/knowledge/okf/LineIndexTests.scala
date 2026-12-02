package morphir.knowledge.okf

import kyo.*
import kyo.test.*

class LineIndexTests extends Test[Any]:

  private def linesOf(source: String): List[Int] =
    val index = LineIndex.of(source)
    (0 to source.length).map(index.lineOf).toList

  "LineIndex" - {

    "counts lines from 1" in
      assert(linesOf("ab\nc\n") == List(1, 1, 1, 2, 2, 3))

    "puts every offset of an empty source on line 1" in
      assert(linesOf("") == List(1))

    "counts a CRLF as one line ending" in
      assert(linesOf("a\r\nb") == List(1, 1, 1, 2, 2))

    "counts a lone CR as a line ending, as CommonMark does" in
      assert(linesOf("a\rb") == List(1, 1, 2, 2))

    "clamps an offset outside the source" in {
      val index = LineIndex.of("a\nb")
      assert(index.lineOf(-1) == 1)
      assert(index.lineOf(99) == 2)
    }
  }

  "Concept.lineOf" - {

    "counts the frontmatter lines" in {
      val source = "---\ntype: Table\ntitle: Orders\n---\n\nBody.\n"
      Concept.parse("orders.md", source) match
        case Result.Success(concept) => assert(concept.lineOf(source.indexOf("Body")) == 6)
        case other                   => throw new AssertionError(s"did not parse: $other")
    }
  }
