package morphir.knowledge.hosting.browser

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.*
import morphir.knowledge.okf.*

/** The scenario "Browser host" of the knowledge-hosting specification. That this suite links is half of the test. */
class BrowserHostTests extends Test[Any]:

  private def get[E, A](result: Result[E, A]): A = result.getOrElse(throw IllegalStateException(s"got $result"))

  private val files: Map[StorePath, String] = Map(
    "kb/acme/index.md"         -> "---\nokf_version: \"0.3\"\n---\n\n# Acme\n\n* [Use YAML](0001-use-yaml.md)\n",
    "kb/acme/0001-use-yaml.md" -> "---\ntype: Decision Record\nstate: Done\n---\n\n[x](../gone.md)\n"
  ).map((path, text) => (get(StorePath.parse(path)), text))

  "a host without Node modules" - {
    "checks a knowledge base in memory" in {
      val rules = RulePlan.merge(
        Chunk(RuleSets.okfV03Conformance, RuleSets.advisory),
        PolicyLayer(sources = Chunk(RuleSource.FromProfile(RecordProfile(Set(RecordType.Decision)))))
      )
      val checks = Memo.run(
        Env.runLayer(
          KnowledgeReader.memoryLayer(get(StorePath.parse("kb")), files),
          SourceHistory.noneLayer,
          KnowledgeChecks.layer
        )(Env.use[KnowledgeChecks](_.check(CheckPlan(rules))))
      )
      checks.map(result =>
        assert(
          result.report.findings.map(_.rule.value) == Chunk(
            "decision-state-unknown",
            "concept-missing-description",
            "concept-missing-title",
            "decision-decided-missing",
            "link-broken"
          )
        )
      )
    }
    "gives a record a new id in memory" in {
      val index =
        "---\nokf_version: \"0.3\"\nrecord_prefixes: {KB: The tool}\n---\n\n# Acme\n\n* [Use YAML](0001-use-yaml.md)\n"
      val record = DocKey(get(BundleLabel.parse("acme")), "0001-use-yaml.md")
      for
        store <-
          KnowledgeStore.memory(get(StorePath.parse("kb")), files + (get(StorePath.parse("kb/acme/index.md")) -> index))
        editor <- Env.run(store: KnowledgeReader)(RecordEditor.live)
        plan   <- editor.planNewId(NewIdRequest(record, NewId.Next(Present(get(IdPrefix.parse("KB"))))))
        _      <- store.commit(plan.edits)
        after  <- store.snapshot
      yield assert(
        after.texts.keys.map(_.value).toList.sorted == List("kb/acme/KB-0001-use-yaml.md", "kb/acme/index.md")
      )
    }
  }
