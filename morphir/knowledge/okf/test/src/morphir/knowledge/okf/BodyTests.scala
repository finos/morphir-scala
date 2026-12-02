package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.langkit.markdown.MdNode

class BodyTests extends Test[Any]:

  private def conceptOf(source: String): Concept =
    Concept.parse("orders.md", source) match
      case Result.Success(concept) => concept
      case other                   => throw new AssertionError(s"did not parse: $other")

  private def nodesOf(node: MdNode): Chunk[MdNode] = node +: node.childNodes.flatMap(nodesOf)

  private def bodyOf(markdown: String): Chunk[MdNode] = nodesOf(conceptOf(s"---\ntype: Table\n---\n$markdown").body)

  "a concept body" - {

    "holds a GFM table" in {
      val rows = bodyOf("| a | b |\n| - | - |\n| 1 | 2 |\n").collect { case table: MdNode.Table => table.rows.size }
      assert(rows == Chunk(1))
    }

    "holds a footnote reference and its definition" in {
      val nodes = bodyOf("Grew[^q3].\n\n[^q3]: Report.\n")
      assert(nodes.collect { case reference: MdNode.FootnoteReference => reference.label } == Chunk("q3"))
      assert(nodes.collect { case definition: MdNode.FootnoteDefinition => definition.label } == Chunk("q3"))
    }

    "leaves the other GFM extensions as text" in {
      val nodes = bodyOf("~~old~~ https://example.com\n\n- [x] done\n")
      assert(nodes.collect { case node: (MdNode.Delete | MdNode.Link) => node }.isEmpty)
      assert(nodes.collect { case item: MdNode.ListItem => item.checked } == Chunk(Absent))
    }
  }

  "citations" - {

    val cited =
      """---
        |type: Metric
        |sources:
        |  - id: q3-report
        |    resource: https://example.com/q3
        |  - id: plan
        |    resource: https://example.com/plan
        |---
        |Grew[^q3-report] as planned[^plan],
        |and again[^q3-report].
        |
        |[^q3-report]: Page 4.
        |[^plan]: Page 1.
        |""".stripMargin

    "pair each reference with its line and its source, in source order" in {
      val found = conceptOf(cited).citations.map(c => (c.label, c.line, c.source.flatMap(_.id)))
      assert(
        found == Chunk(
          ("q3-report", Present(9), Present("q3-report")),
          ("plan", Present(9), Present("plan")),
          ("q3-report", Present(10), Present("q3-report"))
        )
      )
    }

    "give each cited source once, in order of first reference" in
      assert(conceptOf(cited).citedSources.map(_.id) == Chunk(Present("q3-report"), Present("plan")))

    "have no source for an ordinary footnote" in {
      val concept = conceptOf("---\ntype: Metric\n---\nText[^aside].\n\n[^aside]: A note.\n")
      assert(concept.citations == Chunk(Citation("aside", Present(4), Absent)))
      assert(concept.citedSources.isEmpty)
    }

    "compare the label with the id exactly" in {
      val source  = "---\ntype: M\nsources: [{id: Q3, resource: a}, {id: q3, resource: b}]\n---\nX[^q3].\n\n[^q3]: n\n"
      val concept = conceptOf(source)
      assert(concept.citedSources.map(_.resource) == Chunk("b"))
    }

    "take the first of two sources with one id" in {
      val source = "---\ntype: M\nsources: [{id: q, resource: a}, {id: q, resource: b}]\n---\nX[^q].\n\n[^q]: n\n"
      assert(conceptOf(source).citedSources.map(_.resource) == Chunk("a"))
    }

    "include a reference inside a footnote" in {
      val concept = conceptOf("---\ntype: M\n---\nX[^a].\n\n[^a]: See[^b].\n[^b]: n\n")
      assert(concept.citations.map(_.label) == Chunk("a", "b"))
    }
  }
