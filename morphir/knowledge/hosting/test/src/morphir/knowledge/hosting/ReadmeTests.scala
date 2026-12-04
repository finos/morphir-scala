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

  val records = Map(
    "kb/acme/index.md" ->
      "---\nokf_version: \"0.3\"\nrecord_prefixes: {KB: The tool}\n---\n\n# Acme\n\n* [0001](0001-use-yaml.md)\n",
    "kb/acme/0001-use-yaml.md" -> "---\ntype: Decision Record\nstate: Accepted\n---\n\n# 0001: Use YAML\n"
  )

  def giveNewId(
      store: KnowledgeStore,
      request: NewIdRequest
  ): NewIdPlan < (Abort[HostingException | RecordEditException] & Async) =
    for
      editor <- Env.run(store: KnowledgeReader)(RecordEditor.live)
      plan   <- editor.planNewId(request)
      _      <- store.commit(plan.edits)
      _      <- editor.verify(plan)
    yield plan

  "the README" - {
    "shows the finding of its example" in
      Env.run(Fixtures.get(reader))(Env.run(SourceHistory.none)(checked)).map(result =>
        assert(Fixtures.shown(result) == List("kb/acme/0001-use-yaml.md:5 error decision-state-unknown"))
      )
    "shows the new id of its record" in {
      val record = DocKey(Fixtures.get(BundleLabel.parse("acme")), "0001-use-yaml.md")
      val id     = NewId.Next(Present(Fixtures.get(IdPrefix.parse("KB"))))
      for
        store <- KnowledgeStore.memory(
          Fixtures.store("kb"),
          records.map((path, text) => (Fixtures.store(path), text))
        )
        plan <- giveNewId(store, NewIdRequest(record, id))
      yield assert(
        plan.changes.map(change => (change.file.value.stripPrefix("kb/acme/"), change.line, change.after.mkString)) ==
          Chunk(
            ("KB-0001-use-yaml.md", 4, "former_ids: [\"0001\"]"),
            ("KB-0001-use-yaml.md", 7, "# KB-0001: Use YAML"),
            ("index.md", 8, "* [KB-0001](KB-0001-use-yaml.md)")
          )
      )
    }
  }
