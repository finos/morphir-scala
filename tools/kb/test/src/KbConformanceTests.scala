import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.{RecordProfile, RecordType}
import morphir.knowledge.okf.RuleSets

/**
 * The scenarios of the knowledge-base-conformance specification, and the changes that came with the knowledge
 * libraries. The rules themselves have their tests in `morphir.knowledge.okf` and `morphir.knowledge.hosting`.
 */
class KbConformanceTests extends Test[Any]:

  import KbFixtures.{directory, findingsFor, now, withStore}

  private def concept(title: String, keys: String = "", body: String = "Body."): String =
    s"---\ntype: Note\ntitle: $title\ndescription: Text.\n$keys---\n\n$body\n"

  private def index(body: String, keys: String = ""): String = s"---\nokf_version: \"0.3\"\n$keys---\n\n$body\n"

  /** The findings about one file of the bundle `demo`, with their severity and their line. */
  private def about(path: String)(found: Seq[Finding]): Seq[(String, Severity, Option[Int])] =
    found.filter(_.path == s"kb/bundles/demo/$path").filterNot(_.check == "concept-not-indexed")
      .map(f => (f.check, f.severity, f.line))

  private def checks(found: Seq[Finding]): Seq[String] = found.map(_.check)

  "the rules of the OKF library" - {
    "report an undated log section as an error" in
      findingsFor("log.md" -> "# Log\n\n## Last week\n\n* x\n").map(found =>
        assert(about("log.md")(found) == Seq(("log-undated-section", Severity.Error, Some(3))))
      )
    "report a footnote that names no source, with its line" in
      findingsFor("a.md" -> concept("A", body = "A claim.[^spec]\n\n[^spec]: The spec.")).map(found =>
        assert(about("a.md")(found) == Seq(("citation-unresolved", Severity.Warn, Some(7))))
      )
    "do not have a second finding for a file without frontmatter" in
      findingsFor("notes.md" -> "# Notes\n").map(found =>
        assert(about("notes.md")(found) == Seq(("concept-no-frontmatter", Severity.Error, Some(1))))
      )
    "have the severities of this repository" in
      findingsFor(
        "a.md" -> concept("A", "title: B\n", "[x](/gone.md)"),
        "b.md" -> concept("C", "superseded_by: /a.md\n", "[x](/../demo/a.md)")
      ).map { found =>
        assert(
          about("a.md")(found).map((check, severity, _) => (check, severity)) ==
            Seq("frontmatter-duplicate-key" -> Severity.Error, "link-broken" -> Severity.Error)
        )
        assert(
          about("b.md")(found).map((check, severity, _) => (check, severity)) ==
            Seq("superseded-by-not-deprecated" -> Severity.Error, "link-escapes-bundle" -> Severity.Error)
        )
      }
    "report a stray as an error, and not the README.md of a group" in
      withStore("kb/bundles/stray.md" -> "# x\n", "kb/bundles/group/README.md" -> "# x\n")(kb =>
        KbCheck.run(kb, None, now)
      ).map(found =>
        assert(
          found.filter(_.check == "stray-markdown").map(f => (f.path, f.severity)) ==
            Seq("kb/bundles/stray.md" -> Severity.Error)
        )
      )
  }

  "a link to a file of the repository" - {
    "is accepted when the file exists, and is an error when it does not" in
      withStore(
        ".agents/styles/altitude.md" -> "# Altitude\n",
        "kb/bundles/demo/a.md"       ->
          concept(
            "A",
            body = "[x](../../../.agents/styles/altitude.md) [y](../../../.agents) [z](../../../docs/gone.md)"
          )
      )(kb => KbCheck.run(kb, None, now)).map(found =>
        assert(
          found.filter(_.check.startsWith("link")).map(f => (f.check, f.message)) ==
            Seq("link-broken" -> "the link to `../../../docs/gone.md` does not resolve")
        )
      )
  }

  "a mirrored document" - {
    val mirror = Seq(
      "sync.yaml" -> "repo: finos/morphir\nroot: sources\n",
      "index.md"  -> index("* [Docs](/sources/docs/index.md)\n* [A](/sources/a.md)\n")
    )

    def mirrored(files: (String, String)*): Seq[Finding] < (Async & Abort[Throwable]) =
      findingsFor(mirror ++ files.map((path, text) => (s"sources/$path", text))*)
        .map(_.filter(_.path.contains("/sources/")))

    "is held only to the rules of its list" in
      mirrored(
        "docs/index.md" -> concept("Docs", "sidebar: x\n"),
        "a.md"          -> concept("Docs", "status: partial\nstale_after: 2020-01-01\n"),
        "b.md"          -> concept("B", "x: 1\nx: 2\n")
      ).map(found =>
        assert(
          found.map(f => (f.check, f.path.stripPrefix("kb/bundles/demo/sources/"))).sorted ==
            Seq("concept-not-indexed" -> "b.md", "frontmatter-duplicate-key" -> "b.md")
        )
      )
    "has only a warning for a link to a file that does not exist, and none for a route of the site" in
      mirrored(
        "a.md" -> concept("A", body = "[x](../modules.md) [y](/schemas/ir.yaml) [z](../migration-guide/)")
      ).map(found => assert(found.map(f => (f.check, f.severity)) == Seq("link-broken-upstream" -> Severity.Warn)))
    "must have a type, with or without frontmatter" in
      mirrored("a.md" -> "---\ntitle: A\n---\n", "docs/index.md" -> "# Docs\n").map { found =>
        assert(checks(found) == Seq("concept-missing-type", "concept-missing-type"))
        assert(found.forall(_.hint.exists(_.contains("kb sync pull"))))
      }
  }

  "a change of a rule" - {
    "is there for a YAML error in a reserved file, which gives only that error" in
      findingsFor("sub/index.md" -> "---\na: [\n---\n", "sub/log.md" -> "---\n- a\n---\n").map(found =>
        assert(
          found.filter(_.path.contains("/sub/")).map(_.check) == Seq("frontmatter-invalid", "frontmatter-invalid")
        )
      )
    "is there for a YAML error in a root index, where the bundle is still found" in
      findingsFor("index.md" -> "---\nokf_version: \"0.3\"\ntitle: [\n---\n").map(found =>
        assert(checks(found.filter(_.severity == Severity.Error)) == Seq("frontmatter-invalid"))
      )
    "is there for a path that starts with a dot, which is not read" in
      findingsFor(".drafts/a.md" -> "no frontmatter", ".b.md" -> "no frontmatter").map(found =>
        assert(found.forall(!_.path.contains("/.")))
      )
    "is there for a title, which each concept after the first one repeats" in
      findingsFor("a.md" -> concept("Same"), "b.md" -> concept("same"), "c.md" -> concept("Same")).map(found =>
        assert(
          found.filter(_.check == "duplicate-title").map(_.path) == Seq("kb/bundles/demo/b.md", "kb/bundles/demo/c.md")
        )
      )
    "is there for an index entry, which must start with a link and can be relative" in
      findingsFor(
        "index.md" -> index("See [A](/a.md).\n\n* [B](b.md) - Text.\n* [C](c.md)\n* [D](d.md) - Other.\n"),
        "a.md"     -> concept("A"),
        "b.md"     -> concept("B"),
        "c.md"     -> concept("C"),
        "d.md"     -> concept("D")
      ).map { found =>
        assert(found.filter(_.check == "concept-not-indexed").map(_.path) == Seq("kb/bundles/demo/a.md"))
        assert(found.filter(_.check == "index-description-drift").flatMap(_.line) == Seq(8, 9))
      }
    "is there for a figure in a fence of tildes, and for one in a list" in
      findingsFor(
        "a.md"  -> concept("A", body = "~~~mermaid\nflowchart LR\n~~~\n\nText.\n\n* Item\n\n  ![x](x.svg)\n"),
        "b.md"  -> concept("B", body = "![x](x.svg)\n**Figure 1:** The picture.\n\nText with ![x](x.svg) in it.\n"),
        "x.svg" -> ""
      ).map { found =>
        val figures = found.filter(_.check.startsWith("figure-"))
        assert(figures.map(f => (f.path.split('/').last, f.check, f.line)) ==
          Seq(("a.md", "figure-caption-missing", Some(7)), ("a.md", "figure-caption-missing", Some(15))))
      }
  }

  "the intents" - {
    def intent(keys: String): String =
      s"---\ntype: Intent\ntitle: A\ndescription: Text.\ncreated: 2026-07-28\nstate_since: 2026-07-28\n$keys---\n\nBody.\n"
    val root = index("# Intent\n", "intent: true\nsystem: pkg:maven/a/b\ncapability_bundle: demo\n")

    def intents(files: (String, String)*): Option[Seq[Finding]] < (Async & Abort[Throwable]) =
      withStore(files.map((path, text) => (s"kb/bundles/$path", text))*)(KbCheck.intents(_, now))

    "are not there without an intent bundle" in
      intents("demo/0001-a.md" -> intent("state: x\n")).map(found => assert(found.isEmpty))
    "are checked in every intent bundle, and nothing else is" in
      intents(
        "one/index.md"  -> root,
        "one/0001-a.md" -> intent("state: in-progress\n"),
        "two/index.md"  -> root.replace("intent: true", "intent: \"TRUE\""),
        "two/0001-a.md" -> intent("state: Backlog\n"),
        "demo/bad.md"   -> concept("Bad", "superseded_by: /a.md\n")
      ).map(found =>
        assert(
          found.map(_.map(f => (f.check, f.path))) == Some(Seq(
            "intent-kind-missing" -> "kb/bundles/one/0001-a.md",
            "intent-kind-missing" -> "kb/bundles/two/0001-a.md"
          ))
        )
      )
    "must have status: deprecated with superseded_by, in both commands" in {
      val files = Seq(
        "kb/bundles/one/index.md"  -> root,
        "kb/bundles/one/0001-a.md" -> intent("state: Backlog\nkind: bug\nsuperseded_by: /0002-b.md\n"),
        "kb/bundles/one/0002-b.md" -> intent("state: Backlog\nkind: bug\n")
      )
      withStore(files*)(kb => KbCheck.intents(kb, now).map(one => KbCheck.run(kb, None, now).map(two => (one, two))))
        .map { (one, two) =>
          assert(one.map(checks) == Some(Seq("superseded-by-not-deprecated")))
          assert(checks(two.filter(_.severity == Severity.Error)) == Seq("superseded-by-not-deprecated"))
        }
    }
  }

  "kb refresh markdown" - {
    def refreshed(files: (String, String)*): (Seq[RefreshAction], Seq[Finding], String) < (Async & Abort[Throwable]) =
      KbFixtures.withFiles(files*).map { kb =>
        for
          actions <- KbRefresh.refreshMarkdown(kb, addMissing = true, section = "Orientation", dryRun = false)
          after   <- KbStore.load(kb.root)
          found   <- KbCheck.run(after, None, now)
          text    <- Path.runReadOnly((kb.root / "bundles" / "demo" / "index.md").read)
        yield (actions, found.filter(f => KbCheck.IndexRules.contains(f.check)), text)
      }

    "adds an entry for a concept that only a sentence links to" in
      refreshed("index.md" -> index("# Demo\n\nSee [A](/a.md).\n"), "a.md" -> concept("A")).map {
        (actions, found, text) =>
          assert(found.isEmpty, s"got $found")
          assert(actions.map(_.kind) == Seq(RefreshKind.EntryAdded))
          assert(text.contains("\n* [A](/a.md) - Text.\n"), text)
      }
    "corrects a relative entry, one without a text and one on two lines, and keeps their links" in
      refreshed(
        "index.md" -> index(
          "# Demo\n\n## Orientation\n\n* [A](a.md) - Old\n  words.\n* [B `x`](/b.md)\n- [C](<c.md> \"title\") — Old.\n\nEnd.\n"
        ),
        "a.md" -> concept("A"),
        "b.md" -> concept("B"),
        "c.md" -> concept("C"),
        "d.md" -> concept("D")
      ).map { (actions, found, text) =>
        assert(found.isEmpty, s"got $found")
        assert(actions.map(_.kind) == Seq.fill(3)(RefreshKind.DescriptionFixed) :+ RefreshKind.EntryAdded)
        assert(
          text.contains(
            "* [A](a.md) - Text.\n* [B `x`](/b.md) - Text.\n- [C](<c.md> \"title\") - Text.\n* [D](/d.md) - Text.\n"
          ),
          text
        )
      }
    "replaces only the paragraph of an entry, and keeps the other blocks of its list item (regression)" in
      refreshed(
        "index.md" -> index(
          "# Demo\n\n* [A](/a.md) - Old.\n  > Important.\n* [B](/b.md) - Old\nwords.\n* [C](/c.md) - Old\n  words.\n" +
            "  ```text\n  code\n  ```\n* [D](/d.md) - Old.\n  # Heading\n"
        ),
        "a.md" -> concept("A"),
        "b.md" -> concept("B"),
        "c.md" -> concept("C"),
        "d.md" -> concept("D")
      ).map { (actions, found, text) =>
        assert(found.isEmpty, s"got $found")
        assert(actions.length == 4)
        assert(
          text.contains(
            "* [A](/a.md) - Text.\n  > Important.\n* [B](/b.md) - Text.\n* [C](/c.md) - Text.\n" +
              "  ```text\n  code\n  ```\n* [D](/d.md) - Text.\n  # Heading\n"
          ),
          text
        )
      }
    "adds an entry after the last one, also when that one continues without an indent" in
      refreshed(
        "index.md" -> index("# Demo\n\n## Orientation\n\n* [A](/a.md) - Some\ntext.\n"),
        "a.md"     -> concept("A").replace("description: Text.", "description: Some text."),
        "b.md"     -> concept("B")
      ).map { (actions, found, text) =>
        assert(found.isEmpty, s"got $found")
        assert(actions.map(_.kind) == Seq(RefreshKind.EntryAdded))
        assert(text.endsWith("* [A](/a.md) - Some\ntext.\n* [B](/b.md) - Text.\n"), text)
      }
  }

  "a pinned source" - {
    "is compared with a checkout, and not without one" in {
      val commit = "0123456789"
      val source = s"sources:\n  - resource: https://github.com/finos/morphir/blob/$commit/README.md\n"
      withStore("kb/bundles/demo/a.md" -> concept("A", source), ".refs/finos/other/x" -> "")(kb =>
        for
          refs    <- KbCheck.run(kb, Some(Path((kb.root.parts.dropRight(1) :+ ".refs")*)), now)
          without <- KbCheck.run(kb, None, now)
        yield (refs, without)
      ).map { (refs, without) =>
        assert(refs.filter(_.check.startsWith("source-")).map(f => (f.check, f.severity)) ==
          Seq("source-ref-missing" -> Severity.Info))
        assert(!without.exists(_.check.startsWith("source-")))
      }
    }
  }

  "references/checks.md" - {
    "has every rule that the check commands can report" in {
      // Mill gives the root of the repository to a test process.
      val root   = Path(sys.env.getOrElse("MILL_WORKSPACE_ROOT", sys.props("user.dir")))
      val policy = KbPolicy(morphir.knowledge.hosting.MirrorPolicy.none)
      val sets   = Chunk(RuleSets.okfV03Conformance, RuleSets.advisory) ++ policy.ruleSets ++
        RecordProfile(Set(RecordType.Decision, RecordType.Intent)).ruleSets
      val names = sets.flatMap(_.rules).map(_.name.value).toSet - "markdown-not-concept" ++
        Set("source-ref-missing", "source-commit-drift", "source-path-missing")
      for
        text    <- Path.runReadOnly(directory(root, ".claude/skills/kb/references/checks.md").read)
        sync    <- Path.runReadOnly(directory(root, "tools/kb/src/KbSync.scala").read)
        command <- Path.runReadOnly(directory(root, "tools/kb/src/kb.scala").read)
      yield
        val ofSync  = "\"(sync-[a-z-]+)\"".r.findAllMatchIn(sync + command).map(_.group(1)).toSet
        val missing = (names ++ ofSync).filterNot(name => text.contains(s"`$name`"))
        assert(ofSync.size > 5 && missing.isEmpty, s"missing: $missing")
    }
  }

/** Runs the check commands in a subprocess, as [[KbCommandSpec]] does, for what only a process shows. */
class KbCheckCommandTests extends Test[Any]:

  import KbFixtures.{command, withStore}

  private def run(files: (String, String)*)(args: String*): (Int, String) < (Async & Abort[Throwable]) =
    withStore(files.map((path, text) => (s"kb/bundles/demo/$path", text))*)(kb => command(kb.root, args*))

  /** The report in an output that also has what the process wrote on the other stream. */
  private def json(out: String): ujson.Value = ujson.read(out.slice(out.indexOf('{'), out.lastIndexOf('}') + 1))

  /** The `sync-*` findings of a JSON report. */
  private def sync(out: String): List[(String, String)] =
    json(out)("findings").arr.toList.map(f => (f("check").str, f("path").str))
      .filter((check, _) => check.startsWith("sync-"))

  private val broken  = "a.md" -> "---\ntype: T\ntitle: A\ndescription: B.\n---\n\nText.\n\n[x](/gone.md)\n"
  private val warning = "a.md" -> "---\ntype: T\ntitle: A\n---\n\nText.\n"

  "kb check" - {
    "writes the counts and the findings as JSON" in
      run(broken)("check", "--json").map { (exit, out) =>
        val report = json(out)
        val found  = report("findings").arr.filter(_("check").str == "link-broken").toList
        assert(exit != 0 && report("errors").num == 1)
        assert(report.obj.keySet == Set("errors", "warnings", "infos", "findings"))
        assert(found.map(f => (f("severity").str, f("path").str, f("line").num)) ==
          List(("error", "kb/bundles/demo/a.md", 9)))
        assert(found.map(_("hint").isNull) == List(true))
      }
    "fails for a warning only with --strict" in
      (for
        (exit, _)   <- run(warning)("check")
        (strict, _) <- run(warning)("check", "--strict")
      yield assert(exit == 0 && strict != 0))
    "gives a broken link as a warning with --allow-dangling" in
      run(broken)("check", "--allow-dangling").map((exit, out) =>
        assert(exit == 0 && out.contains("warn   link-broken"), out)
      )
    "still compares a mirror with its lock file with --no-provenance, and names a file that is not there" in
      run(
        "sync.yaml"      -> "upstream:\n  repo: finos/morphir\nroot: sources\nmappings:\n  - docs/**\n",
        "sync.lock.yaml" ->
          """repo: finos/morphir
            |base_commit: 0123456789abcdef0123456789abcdef01234567
            |files:
            |  - path: docs/gone.png
            |    kind: asset
            |    upstream_sha256: 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef
            |""".stripMargin
      )("check", "--no-provenance", "--json").map((exit, out) =>
        assert(
          exit != 0 && sync(out) == List("sync-lock-drift" -> "kb/bundles/demo/sources/docs/gone.png"),
          out
        )
      )
    "names the sync.yaml that it cannot use" in
      run("sync.yaml" -> "upstream:\n  repo: finos/morphir\nmappings: []\n")("check", "--json").map((exit, out) =>
        assert(exit != 0 && sync(out) == List("sync-manifest-invalid" -> "kb/bundles/demo/sync.yaml"), out)
      )
    "fails when there is no knowledge base, and names the directory" in
      withStore()(kb => command(kb.root / "gone", "check")).map((exit, out) =>
        assert(exit != 0 && out.contains("bundles"), out)
      )
  }

  "kb intent check" - {
    "fails with the advice to make an intent bundle" in
      run()("intent", "check").map((exit, out) => assert(exit != 0 && out.contains("kb intent init"), out))
    "measures at the start of the --date day" in {
      val files = Seq(
        "index.md" ->
          "---\nokf_version: \"0.3\"\nintent: true\nsystem: pkg:a/b\ncapability_bundle: demo\n---\n\n* [A](0001-a.md) - B.\n",
        "0001-a.md" ->
          "---\ntype: Intent\ntitle: A\ndescription: B.\nkind: bug\nstate: InProgress\ncreated: 2026-07-28\nstate_since: 2026-07-28\n---\n"
      )
      for
        (early, _)  <- run(files*)("intent", "check", "--strict", "--date", "2026-09-26")
        (late, out) <- run(files*)("intent", "check", "--strict", "--date", "2026-09-27")
      yield assert(early == 0 && late != 0 && out.contains("for 61 days"), out)
    }
  }
