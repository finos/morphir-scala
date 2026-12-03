package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.Fixtures.*
import morphir.knowledge.okf.*

/** The scenarios of the knowledge-hosting specification about a check. */
class KnowledgeChecksTests extends Test[Any]:

  /** A reader that keeps the paths that it is asked about. */
  private final class Asked(reader: KnowledgeReader) extends KnowledgeReader:
    @volatile var paths: List[String] = Nil
    @volatile var snapshots: Int      = 0

    def snapshot: StoreSnapshot < (Abort[HostingException] & Async) =
      snapshots += 1
      reader.snapshot.map(view =>
        new StoreSnapshot:
          export view.{assets, directory, texts}
          def existing(asked: Set[StorePath]): OtherPaths < (Abort[HostingException] & Async) =
            paths = paths ++ asked.map(_.value).toList.sorted
            view.existing(asked)
      )

  private def changed(files: (String, String)*): Map[String, String] =
    example ++ files.map((path, text) => (s"kb/bundles/$path", text))

  private def indexed(paths: String*): String =
    s"---\nokf_version: \"0.3\"\n---\n\n${paths.map(path => s"* [x]($path) - Text.\n").mkString}"

  "a check" - {
    "gives the same report for files in memory and on disk" in
      (for
        root   <- directory(changed("acme/bad.md" -> "no frontmatter"))
        disk   <- check(KnowledgeReader.disk(root, bundles))
        memory <- check(memory(changed("acme/bad.md" -> "no frontmatter")))
      yield
        assert(shown(memory) == List("kb/bundles/acme/bad.md:1 warn markdown-not-concept"))
        assert(disk.report == memory.report))
    "asks about the links that leave the bundles, and only about those" in {
      val reader = Asked(memory(example))
      check(reader).map { result =>
        assert(shown(result).isEmpty)
        assert(reader.paths == List("docs/guide.md"))
        assert(reader.snapshots == 1)
      }
    }
    "asks nothing when every link is known" in {
      val reader = Asked(memory(changed("acme/orders.md" -> note("Orders"))))
      check(reader).map(_ => assert(reader.paths.isEmpty))
    }
    "reports a link to a path that does not exist" in
      check(memory(example - "docs/guide.md")).map(result =>
        assert(shown(result) == List("kb/bundles/acme/orders.md:7 warn link-broken"))
      )
    "is about the texts of the reader, such as those that an editor did not save" in
      check(memory(changed("acme/orders.md" -> concept("type: Table\ntitle: Orders")))).map(result =>
        assert(found(result, "concept") == List("kb/bundles/acme/orders.md concept-missing-description"))
      )
    "knows a file that an editor added or renamed, and not its old name" in {
      val renamed = example - "kb/bundles/acme/orders.md" ++ Map(
        "kb/bundles/acme/sales.md" -> note("Sales"),
        "kb/bundles/acme/index.md" -> indexed("orders.md", "sales.md")
      )
      check(memory(renamed)).map(result =>
        assert(found(result, "link") == List("kb/bundles/acme/index.md link-broken"))
      )
    }
    "uses the instant of the plan" in {
      val reader = memory(changed("acme/orders.md" -> note("Orders", "stale_after: 2026-11-01")))
      check(reader, CheckPlan(rules(), asOf = Present(instant("2026-12-02T00:00:00Z")))).map(result =>
        assert(found(result, "stale") == List("kb/bundles/acme/orders.md stale-after-passed"))
      )
    }
    "uses the clock without an instant in the plan" in {
      val reader = memory(changed("acme/orders.md" -> note("Orders", "stale_after: 2026-11-01")))
      Clock.withTimeControl(control =>
        control.set(instant("2026-10-01T00:00:00Z")).andThen(check(reader, CheckPlan(rules())))
      ).map(result => assert(shown(result).isEmpty))
    }
    "has the rules, the severities and the profiles of the plan only" in {
      val quiet = RulePlan.merge(
        Chunk(RuleSets.advisory),
        PolicyLayer(severities = Chunk(rule("link-broken") -> Severity.Error))
      )
      val files = example - "docs/guide.md" +
        ("kb/bundles/acme/0001-x.md" -> concept("type: Decision Record\nstate: x"))
      check(memory(files), CheckPlan(quiet)).map { result =>
        assert(result.report.ofRule(rule("link-broken")).map(_.severity) == Chunk(Severity.Error))
        assert(found(result, "decision").isEmpty)
      }
    }
    "loads the files and the links with the profiles of the plan" in {
      val templates = new Profile:
        def name                                 = "templates"
        override def treatsAsAsset(path: String) = path.startsWith("templates/")
      val related = new Profile:
        def name                                                  = "related"
        override def relations(bundle: Placed, document: Concept) =
          if document.path == "orders.md" then Chunk(Link("related", "../../../docs/guide.md")) else Chunk.empty
      val reader = Asked(memory(changed(
        "acme/templates/decision.md" -> "a template",
        "acme/orders.md"             -> concept("type: Table\ntitle: Orders\ndescription: Text.")
      )))
      check(reader, plan(templates, related)).map { result =>
        assert(shown(result).isEmpty)
        assert(reader.paths == List("docs/guide.md"))
      }
    }
    "gives the file of each finding" in
      check(memory(changed("acme/orders.md" -> note("Orders", "status: x")))).map { result =>
        val files =
          result.report.findings.flatMap(_.subject.document.toChunk).flatMap(result.knowledge.pathOf(_).toChunk)
        assert(files == Chunk(store("kb/bundles/acme/orders.md")))
      }
    "fails with the error of the reader" in {
      val error  = HostingException.ReadFailed(store("kb/bundles/acme/orders.md"), "no")
      val reader = new KnowledgeReader:
        def snapshot: StoreSnapshot < (Abort[HostingException] & Async) = Abort.fail(error)
      Abort.run[HostingException](check(reader)).map(result => assert(result.failure == Present(error)))
    }
    "can be supplied as a layer" in
      Memo.run(
        Env.runLayer(
          KnowledgeReader.memoryLayer(bundles, Map.empty, OtherPaths(directories = Set(bundles))),
          SourceHistory.noneLayer,
          KnowledgeChecks.layer
        )(Env.use[KnowledgeChecks](_.check(plan())))
      ).map(result => assert(result.report.findings.isEmpty))
  }

  "the bundles of a snapshot" - {
    def labels(files: (String, String)*): List[String] < (Abort[HostingException] & Async) =
      check(memory(files.map((path, text) => (s"kb/bundles/$path", text)).toMap))
        .map(_.knowledge.bundles.map(placed => s"${placed.label.value} ${placed.root.value}").toList)

    "are the directories whose index has a version, with their path as label" in
      labels(
        "morphir/guide/index.md" -> rootIndex,
        "acme/index.md"          -> rootIndex,
        "plain/index.md"         -> "# Plain\n",
        "typed/index.md"         -> "---\ntitle: Typed\n---\n"
      ).map(found => assert(found == List("acme kb/bundles/acme", "morphir/guide kb/bundles/morphir/guide")))
    "are not inside each other, and names that start in the same way are different" in
      labels("a/index.md" -> rootIndex, "a/b/index.md" -> rootIndex, "a-b/index.md" -> rootIndex).map(found =>
        assert(found == List("a kb/bundles/a", "a-b kb/bundles/a-b"))
      )
    "can be the directory itself" in
      labels("index.md" -> rootIndex).map(found => assert(found == List("bundles kb/bundles")))
    "are found when the YAML of their index has an error" in
      check(memory(changed("acme/index.md" -> "---\nokf_version: \"0.3\"\ntitle: [\n---\n"))).map { result =>
        assert(found(result, "frontmatter") == List("kb/bundles/acme/index.md frontmatter-invalid"))
        assert(result.knowledge.strays.isEmpty)
      }
    "are found when their version has no valid value" in
      Kyo.foreach(Chunk("[\"0.3\"]", "[0.2, 0.3]", "{a: b}", "", "~"))(version =>
        labels("acme/index.md" -> s"---\nokf_version: $version\ntitle: Acme\n---\n")
      ).map(found => assert(found == found.map(_ => List("acme kb/bundles/acme"))))
    "do not have the other Markdown files, which are strays, except a README.md" in
      check(memory(changed("notes.md" -> "# Notes\n", "README.md" -> "# Read me\n", "plain/index.md" -> "# x\n")))
        .map(result =>
          assert(result.knowledge.strays.map(_.value) == Chunk("kb/bundles/notes.md", "kb/bundles/plain/index.md"))
        )
    "give a typed error when a directory cannot be a label" in
      Abort.run[HostingException](check(memory(Map("kb/bundles/a:b/index.md" -> rootIndex)))).map(result =>
        assert(result.failure.exists {
          case HostingException.InvalidKnowledge(OkfError.InvalidLabel(text)) => text == "a:b"
          case _                                                              => false
        })
      )
  }

  "a mirrored tree" - {
    val policy = MirrorPolicy(Chunk(store("kb/bundles/up/sources")), Set(rule("frontmatter-invalid")))
    val files  = changed(
      "up/index.md"           -> indexed("own.md"),
      "up/own.md"             -> note("Own", "status: partial"),
      "up/sources/index.md"   -> note("Index"),
      "up/sources/log.md"     -> "---\ntype: Log\n---\n\n## Last week\n",
      "up/sources/raw.md"     -> "# Raw\n",
      "up/sources/partial.md" -> note("Partial", "status: partial"),
      "up/sources/bad.md"     -> "---\n- x\n---\n"
    )

    "has only the findings of the named rules" in
      check(memory(files), plan().copy(mirrors = policy)).map(result =>
        assert(
          found(result, "").filter(_.startsWith("kb/bundles/up")) ==
            List("kb/bundles/up/own.md status-unknown", "kb/bundles/up/sources/bad.md frontmatter-invalid")
        )
      )
    "has ordinary documents for index.md and log.md" in
      check(memory(files), plan().copy(mirrors = policy)).map { result =>
        val up = result.knowledge.bundles.filter(_.label.value == "up")(0).bundle
        assert(up.subIndexes.isEmpty && up.logs.isEmpty && up.index.isDefined)
        assert(
          up.concepts.map(_.path) ==
            Chunk("own.md", "sources/index.md", "sources/log.md", "sources/partial.md")
        )
        assert(up.skipped.map(_.path) == Chunk("sources/raw.md"))
      }
    "is checked like any other without a policy" in
      check(memory(files)).map(result =>
        assert(found(result, "subindex") == List("kb/bundles/up/sources/index.md subindex-has-frontmatter"))
      )
  }
