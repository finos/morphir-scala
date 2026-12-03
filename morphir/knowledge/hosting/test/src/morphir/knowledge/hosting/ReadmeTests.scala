package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.*

/** The example of the module README. Change both together. */
class ReadmeTests extends Test[Any]:

  val files = Map(
    "kb/acme/index.md" -> "---\nokf_version: \"0.3\"\n---\n\n# Acme\n\n* [Use YAML](0001-use-yaml.md) - We use YAML.\n",
    "kb/acme/0001-use-yaml.md" ->
      """---
        |type: Decision Record
        |title: Use YAML
        |description: We use YAML.
        |state: Done
        |decided: 2026-12-02
        |---
        |
        |See the [guide](../../docs/guide.md).
        |""".stripMargin,
    "docs/guide.md" -> "# Guide\n"
  )

  val reader: Result[OkfError, KnowledgeReader] =
    for
      directory <- StorePath.parse("kb")
      texts     <- Result.collect(files.toSeq.map((path, text) => StorePath.parse(path).map(parsed => (parsed, text))))
    yield KnowledgeReader.memory(directory, texts.toMap)

  val plan = CheckPlan(
    RulePlan.merge(
      base = Chunk(RuleSets.okfV03Conformance, RuleSets.advisory),
      policy = PolicyLayer(sources = Chunk(RuleSource.FromProfile(RecordProfile(Set(RecordType.Decision)))))
    )
  )

  val checked: CheckResult < (Env[KnowledgeReader] & Env[SourceHistory] & Abort[HostingException] & Async) =
    KnowledgeChecks.live.map(_.check(plan))

  "the README" - {
    "shows the finding of its example" in
      Env.run(Fixtures.get(reader))(Env.run(SourceHistory.none)(checked)).map(result =>
        assert(Fixtures.shown(result) == List("kb/acme/0001-use-yaml.md:5 error decision-state-unknown"))
      )
  }
