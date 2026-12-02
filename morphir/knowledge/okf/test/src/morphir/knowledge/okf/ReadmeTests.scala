package morphir.knowledge.okf

import kyo.*
import kyo.test.*

/** The examples of the module README. Change both together. */
class ReadmeTests extends Test[Any]:

  val tables = Map(
    "index.md"  -> "# Tables\n\n* [Orders](orders.md) - The orders.\n",
    "orders.md" -> "---\ntype: Table\ntitle: Orders\n---\n\nSee the [glossary](../shared/glossary.md) and [x](/x.md).\n"
  )
  val shared = Map("glossary.md" -> "---\ntype: Glossary\ntitle: Glossary\ndescription: The words.\n---\n\nWords.\n")

  val knowledge: Result[OkfError, Knowledge] =
    for
      acmeBundle   <- Bundle.parse("acme", tables)
      sharedBundle <- Bundle.parse("shared", shared)
      acme         <- BundleLabel.parse("acme")
      common       <- BundleLabel.parse("shared")
      acmeRoot     <- StorePath.parse("kb/acme")
      commonRoot   <- StorePath.parse("kb/shared")
      all          <- Knowledge(Chunk(Placed(acme, acmeRoot, acmeBundle), Placed(common, commonRoot, sharedBundle)))
    yield all

  val report: Result[OkfError, Report < Sync] =
    knowledge.map(all => Okf.validate(all, Chunk(RuleSets.okfV03Conformance, RuleSets.advisory)))

  val noOwner: Result[OkfError, RuleSet] =
    RuleName.parse("concept-no-owner").map { name =>
      val rule = Rule(
        name,
        Severity.Warning,
        context =>
          context.knowledge.concepts.collect {
            case (placed, concept) if !concept.frontmatter.extensions.contains("owner") =>
              Issue.at(placed.key(concept), "the concept has no `owner`")
          }
      )
      RuleSet("acme", Chunk(rule))
    }

  private def shown(report: Report): List[String] =
    report.findings.map { finding =>
      val subject = finding.subject.document.map(_.show).getOrElse("")
      (Chunk(
        finding.severity.show,
        subject
      ) ++ finding.line.map(_.toString).toChunk :+ finding.rule.value).mkString(" ")
    }.toList

  "the README" - {
    "shows the findings of its example" in
      Fixtures.get(report).map(found =>
        assert(
          shown(found) ==
            List("warn acme:/orders.md 1 concept-missing-description", "warn acme:/orders.md 6 link-broken")
        )
      )
    "shows a rule that runs" in {
      val found = Okf.validateAt(Instant.Epoch, Fixtures.get(knowledge), Chunk(Fixtures.get(noOwner)))
      assert(shown(found) == List("warn acme:/orders.md concept-no-owner", "warn shared:/glossary.md concept-no-owner"))
    }
  }
