package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

/**
 * Validation of a knowledge base about ten times the size of the one in this repository.
 *
 * There is no time limit of its own, because a limit that holds on every CI machine says little. Work that grows with
 * the square of the size runs into the time limit of the test framework.
 */
class LargeBundleTests extends Test[Any]:

  private val size = 2000

  private def path(number: Int): String = f"group-${number / 100}%02d/concept-$number%04d.md"

  /** Each concept links to the next two and to one that does not exist. */
  private def large: Knowledge =
    val concepts = (0 until size).map { number =>
      val links = List((number + 1) % size, (number + 7) % size).map(next => s"[next](/${path(next)})")
      path(number) -> concept(
        s"type: Note\ntitle: Concept $number\ndescription: The concept $number.",
        (links :+ "[gone](gone.md)").mkString("See ", ", ", ".")
      )
    }
    val entries = (0 until size).map(number => s"* [Concept $number](${path(number)}) - The concept $number.\n")
    acme(("index.md" -> entries.mkString("# Notes\n\n", "", "")) +: concepts*)

  "a bundle of 2,000 concepts is walked and validated" in {
    val all    = large
    val graph  = Graph.build(all)
    val report =
      Okf.validateAt(instant("2026-10-23T00:00:00Z"), all, Chunk(RuleSets.okfV03Conformance, RuleSets.advisory))
    assert(graph.edges.size == size * 4)
    assert(graph.orphans(countIndexLinks = false).isEmpty)
    assert(report.findings.size == size)
    assert(report.ofRule(rule("link-broken")).size == size)
  }
