package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

/** One group for each advisory rule: what triggers it, and what does not. */
class AdvisoryTests extends Test[Any]:

  private val october = instant("2026-10-23T00:00:00Z")

  private def validate(all: Knowledge, now: Instant = october): Report =
    Okf.validateAt(now, all, Chunk(RuleSets.advisory))

  /** The findings of one rule over one bundle, as path, line and message. */
  private def check(name: String)(files: (String, String)*): List[(String, Maybe[Int], String)] =
    validate(acme(files*)).ofRule(rule(name))
      .map(finding => (found(finding.subject.document).path, finding.line, finding.message)).toList

  private def paths(name: String)(files: (String, String)*): List[String] =
    check(name)(files*).map((path, _, _) => path)

  private def severity(name: String): Severity =
    found(Maybe.fromOption(RuleSets.advisory.rules.find(_.name == rule(name)))).severity

  "RuleSets.advisory" - {
    "has the rules and the default severities of mission-control, and one for duplicate keys" in {
      val info = Set("frontmatter-unknown-key", "okf-version-unknown")
      assert(
        RuleSets.advisory.rules.map(rule => (rule.name.value, rule.severity)) == Chunk(
          "markdown-not-concept",
          "concept-missing-title",
          "concept-missing-description",
          "status-unknown",
          "stale-after-passed",
          "stale-after-malformed",
          "superseded-by-not-deprecated",
          "duplicate-title",
          "frontmatter-duplicate-key",
          "frontmatter-unknown-key",
          "link-broken",
          "link-escapes-bundle",
          "path-field-v02-fallback",
          "citation-unresolved",
          "source-incomplete",
          "source-duplicate-id",
          "concept-not-indexed",
          "index-description-drift",
          "license-invalid",
          "okf-version-unknown",
          "log-not-newest-first",
          "stray-markdown"
        ).map(name => (name, if info.contains(name) then Severity.Info else Severity.Warning))
      )
    }
    "has nothing to say about a tidy bundle" in {
      val report = validate(
        acme(
          "index.md" -> "---\nokf_version: \"0.3\"\nlicense: MIT\n---\n\n# Tables\n\n* [A](a.md) - The table A.\n",
          "log.md"   -> "# Log\n\n## 2026-10-02\n* x\n\n## 2026-10-01\n* y\n",
          "a.md"     -> concept("type: Table\ntitle: A\ndescription: The table A.", "[Index](index.md)")
        )
      )
      assert(report.findings.isEmpty)
    }
    "runs next to the conformance rules" in {
      val all    = acme("notes.md" -> "---\n- a\n---\n", "orders.md" -> concept("type: Table"))
      val report = Okf.validateAt(october, all, Chunk(RuleSets.okfV03Conformance, RuleSets.advisory))
      assert(
        report.findings.map(finding => (finding.severity, finding.rule.value, finding.subject)) == Chunk(
          (Severity.Error, "frontmatter-invalid", FindingSubject.Document(key("acme", "/notes.md"))),
          (Severity.Warning, "concept-missing-description", FindingSubject.Document(key("acme", "/orders.md"))),
          (Severity.Warning, "concept-missing-title", FindingSubject.Document(key("acme", "/orders.md")))
        )
      )
    }
    "does not report a rule that the caller turns off" in {
      val all    = acme("a.md" -> concept("type: T\ntitle: X"), "b.md" -> concept("type: T\ntitle: X"))
      val config = ValidationConfig(disabled = Set(rule("duplicate-title")))
      assert(validate(all).ofRule(rule("duplicate-title")).nonEmpty)
      val report = Okf.validateAt(october, all, Chunk(RuleSets.advisory), config)
      assert(report.ofRule(rule("duplicate-title")).isEmpty)
      assert(report.ofRule(rule("validation-config-unknown-rule")).isEmpty)
    }
  }

  "markdown-not-concept" - {
    "reports a file without a type or without frontmatter" in
      assert(
        check("markdown-not-concept")("tables/orders.md" -> "---\ntitle: Orders\n---\n", "README.md" -> "# x\n") ==
          List(
            ("/README.md", Present(1), "the Markdown file has no frontmatter and is not a concept"),
            ("/tables/orders.md", Present(1), "the Markdown file has no non-empty `type` and is not a concept")
          )
      )
    "accepts concepts, indexes and logs" in
      assert(
        check("markdown-not-concept")(
          "index.md" -> "# x\n",
          "log.md"   -> "# x\n",
          "a.md"     -> concept("type: T"),
          "b.png"    -> ""
        ).isEmpty
      )
  }

  "concept-missing-title" - {
    "reports a concept once" in
      assert(
        check("concept-missing-title")("a.md" -> concept("type: T")) ==
          List(("/a.md", Present(1), "the concept has no `title`"))
      )
    "accepts a title, and a file that is not a concept" in
      assert(check("concept-missing-title")("a.md" -> concept("type: T\ntitle: A"), "README.md" -> "# x\n").isEmpty)
  }

  "concept-missing-description" - {
    "reports a concept with an empty description" in
      assert(
        check("concept-missing-description")("a.md" -> concept("type: T\ndescription: \"\"")) ==
          List(("/a.md", Present(1), "the concept has no `description`"))
      )
    "accepts a description" in
      assert(check("concept-missing-description")("a.md" -> concept("type: T\ndescription: A.")).isEmpty)
  }

  "status-unknown" - {
    "reports a value outside the vocabulary" in
      assert(
        check("status-unknown")("a.md" -> concept("type: T\nstatus: partial")) ==
          List(("/a.md", Present(3), "`status: partial` is not draft, stable or deprecated"))
      )
    "accepts the defined values and none" in
      assert(
        check("status-unknown")(
          "a.md" -> concept("type: T\nstatus: draft"),
          "b.md" -> concept("type: T\nstatus: deprecated"),
          "c.md" -> concept("type: T")
        ).isEmpty
      )
  }

  "stale-after-passed" - {
    val limited = acme("a.md" -> concept("type: T\nstale_after: 2026-10-01"))

    "reports a concept at or after the instant" in {
      val findings = validate(limited, october).ofRule(rule("stale-after-passed"))
      assert(findings.map(_.line) == Chunk(Present(3)))
      assert(findings(0).message.contains("2026-10-01"))
      assert(validate(limited, instant("2026-10-01T00:00:00Z")).ofRule(rule("stale-after-passed")).length == 1)
    }
    "accepts a concept before the instant, also with the clock effect" in {
      assert(validate(limited, instant("2026-09-30T23:59:59Z")).ofRule(rule("stale-after-passed")).isEmpty)
      Clock.withTimeControl { control =>
        control.set(instant("2026-09-01T00:00:00Z")).andThen {
          Okf.validate(limited, Chunk(RuleSets.advisory)).map(report =>
            assert(report.ofRule(rule("stale-after-passed")).isEmpty)
          )
        }
      }
    }
    "does not report a malformed value" in
      assert(check("stale-after-passed")("a.md" -> concept("type: T\nstale_after: soon")).isEmpty)
  }

  "stale-after-malformed" - {
    "reports a value that is not a timestamp" in
      assert(
        check("stale-after-malformed")("a.md" -> concept("type: T\nstale_after: soon")) ==
          List(("/a.md", Present(3), "`stale_after: soon` is not a valid RFC 3339 timestamp"))
      )
    "accepts a date, a date-time and none" in
      assert(
        check("stale-after-malformed")(
          "a.md" -> concept("type: T\nstale_after: 2026-10-01"),
          "b.md" -> concept("type: T\nstale_after: 2026-10-01T00:00:00+02:00"),
          "c.md" -> concept("type: T")
        ).isEmpty
      )
  }

  "superseded-by-not-deprecated" - {
    "reports a stable concept and one without a status" in
      assert(
        check("superseded-by-not-deprecated")(
          "a.md" -> concept("type: T\nstatus: stable\nsuperseded_by: /new.md"),
          "b.md" -> concept("type: T\nsuperseded_by: /new.md")
        ) == List(
          ("/a.md", Present(4), "`superseded_by` has a meaning only with `status: deprecated`"),
          ("/b.md", Present(3), "`superseded_by` has a meaning only with `status: deprecated`")
        )
      )
    "accepts a deprecated concept" in
      assert(
        check("superseded-by-not-deprecated")("a.md" -> concept("type: T\nstatus: deprecated\nsuperseded_by: /b.md"))
          .isEmpty
      )
  }

  "duplicate-title" - {
    "reports each concept after the first one, without letter case" in
      assert(
        check("duplicate-title")(
          "a.md" -> concept("type: T\ntitle: Use YAML"),
          "b.md" -> concept("type: T\ntitle: use yaml"),
          "c.md" -> concept("type: T\ntitle: Use YAML")
        ) == List(
          ("/b.md", Absent, "the title `use yaml` is also used by /a.md"),
          ("/c.md", Absent, "the title `Use YAML` is also used by /a.md")
        )
      )
    "accepts the same title in two bundles, and in a file that is not a concept" in {
      val all = knowledge(
        placed("a", "a", "a.md" -> concept("type: T\ntitle: X"), "b.md" -> "---\ntitle: X\n---\n"),
        placed("b", "b", "a.md" -> concept("type: T\ntitle: X"))
      )
      assert(validate(all).ofRule(rule("duplicate-title")).isEmpty)
    }
  }

  "frontmatter-duplicate-key" - {
    val sources = "sources:\n  - resource: https://a.example\n    resource: https://b.example\n"
    "reports a key that is there twice, on the line whose value counts" in {
      val files = Seq("a.md" -> concept("type: T\ntitle: A\nstatus: draft\ntitle: B"))
      assert(
        check("frontmatter-duplicate-key")(files*) == List(
          ("/a.md", Present(5), "the key `title` is there more than one time, and only the last value counts")
        )
      )
      assert(acme(files*).concepts.map((_, concept) => concept.frontmatter.title) == Chunk(Present("B")))
    }
    "reports a key that is there three times once" in
      assert(check("frontmatter-duplicate-key")("a.md" -> concept("type: T\nx: 1\nx: 2\nx: 3")).length == 1)
    "reports a key in an entry of a list" in
      assert(
        check("frontmatter-duplicate-key")("a.md" -> concept(s"type: T\n$sources")) == List(
          (
            "/a.md",
            Present(3),
            "the key `resource` is there more than one time in `sources`, and only the last value counts"
          )
        )
      )
    "accepts one key in two entries, and a mapping that an alias repeats" in {
      val entries = "type: T\nsources:\n  - resource: https://a.example\n  - resource: https://b.example"
      val aliases = "type: T\nx: &x {a: 1}\ny: *x\nz: *x"
      assert(check("frontmatter-duplicate-key")("a.md" -> concept(entries), "b.md" -> concept(aliases)).isEmpty)
    }
    "accepts an alias as a key, which the YAML parser reads as a text of its own" in {
      val files = Seq("a.md" -> concept("type: T\nx: &k title\ntitle: A\n*k : B"))
      assert(check("frontmatter-duplicate-key")(files*).isEmpty)
      assert(acme(files*).concepts.map((_, concept) => concept.frontmatter.title) == Chunk(Present("A")))
    }
    "reports an index too" in
      assert(
        paths("frontmatter-duplicate-key")("index.md" -> "---\ntitle: A\ntitle: B\n---\n") == List("/index.md")
      )
  }

  "frontmatter-unknown-key" - {
    "reports a key that neither OKF nor a profile defines" in
      assert(
        check("frontmatter-unknown-key")("a.md" -> concept("type: T\nowner: data\nokf_version: \"0.3\"")) == List(
          ("/a.md", Present(3), "the key `owner` is not in the OKF or profile vocabulary"),
          ("/a.md", Present(4), "the key `okf_version` is not in the OKF or profile vocabulary")
        )
      )
    "accepts the keys of OKF, x- keys and empty keys" in
      assert(
        check("frontmatter-unknown-key")(
          "a.md" -> concept("type: T\ntitle: A\ngenerated: { by: x/1 }\nruntime: sql\nx-acme-owner: data\nowner:")
        ).isEmpty
      )
    "accepts the key of a profile" in {
      val owner = new Profile:
        def name                                      = "owners"
        override def vocabulary: Chunk[KeyDefinition] = Chunk(KeyDefinition("owner"))
      val all    = acme("a.md" -> concept("type: T\nowner: data"))
      val report = Okf.validateAt(october, all, Chunk(RuleSets.advisory), profiles = Chunk(owner))
      assert(report.ofRule(rule("frontmatter-unknown-key")).isEmpty)
    }
  }

  "link-broken" - {
    "reports a link on its line" in
      assert(
        check("link-broken")("a.md" -> concept("type: T", "First.\n\nSee [x](/missing.md#y).")) ==
          List(("/a.md", Present(7), "the link to `/missing.md#y` does not resolve"))
      )
    "reports links of documents that are not concepts" in
      assert(
        paths("link-broken")(
          "index.md"  -> "* [x](gone.md)\n",
          "log.md"    -> "[x](gone.md)\n",
          "README.md" -> "[x](gone.md)\n"
        ) == List("/README.md", "/index.md", "/log.md")
      )
    "accepts documents, assets, directories, other bundles, anchors and URLs" in {
      val bundle = Placed(
        label("acme"),
        store("kb/acme"),
        get(
          Bundle.parse(
            "acme",
            Map(
              "a.md" -> concept(
                "type: T",
                "[1](b/c.md) [2](x.png) [3](b/) [4](../shared/g.md) [5](#x) [6](https://example.com) [7](b/bad.md)"
              ),
              "b/c.md"   -> concept("type: T"),
              "b/bad.md" -> "---\n- a\n---\n"
            ),
            Seq("x.png")
          )
        )
      )
      val all = knowledge(bundle, placed("shared", "kb/shared", "g.md" -> concept("type: T")))
      assert(validate(all).ofRule(rule("link-broken")).isEmpty)
    }
  }

  "link-escapes-bundle" - {
    "reports a bundle-rooted destination that leaves the bundle" in
      assert(
        check("link-escapes-bundle")("a/b.md" -> concept("type: T", "[x](/../shared/g.md)")) ==
          List(("/a/b.md", Present(5), "the link to `/../shared/g.md` leaves the bundle"))
      )
    "accepts a relative one, which is how bundles link to each other" in
      assert(validate(runningExample).ofRule(rule("link-escapes-bundle")).isEmpty)
  }

  "path-field-v02-fallback" - {
    def files(version: String, value: String) = Seq(
      "index.md"       -> s"---\nokf_version: \"$version\"\n---\n",
      "guides/a.md"    -> concept(s"type: T\nstatus: deprecated\nsuperseded_by: $value"),
      "guides/b.md"    -> concept("type: T"),
      "metrics/new.md" -> concept("type: T"),
      "query.sql"      -> "select 1"
    )
    "reports a value that resolves only from the bundle root, and names the file" in {
      val found = check("path-field-v02-fallback")(files("0.2", "metrics/new.md")*)
      assert(found.map((path, line, _) => (path, line)) == List(("/guides/a.md", Present(4))))
      assert(found(0)._3.contains("`superseded_by: metrics/new.md`") && found(0)._3.contains("`/metrics/new.md`"))
    }
    "reports a value that resolves to an asset" in
      assert(paths("path-field-v02-fallback")(files("0.2", "query.sql")*) == List("/guides/a.md"))
    "accepts any other value, and a v0.3 bundle" in {
      assert(check("path-field-v02-fallback")(files("0.2", "b.md")*).isEmpty)
      assert(check("path-field-v02-fallback")(files("0.2", "/metrics/new.md")*).isEmpty)
      assert(check("path-field-v02-fallback")(files("0.2", "gone.md")*).isEmpty)
      assert(check("path-field-v02-fallback")(files("0.3", "metrics/new.md")*).isEmpty)
    }
  }

  "citation-unresolved" - {
    val sourced = "type: T\nsources: [{ id: q3, resource: a }]"

    "reports a footnote that names no source once, on the line of its first reference" in
      assert(
        check("citation-unresolved")("a.md" ->
          concept("type: T", "First.\n\nUp[^q3].\n\nAgain[^q3].\n\n[^q3]: Report.")) ==
          List(("/a.md", Present(7), "footnote `[^q3]` has no `sources` entry with that `id`"))
      )
    "compares the letter case" in
      assert(paths("citation-unresolved")("a.md" -> concept(sourced, "Up[^Q3].\n\n[^q3]: Report.")) == List("/a.md"))
    "accepts a footnote that names a source" in
      assert(check("citation-unresolved")("a.md" -> concept(sourced, "Up[^q3].\n\n[^q3]: Report.")).isEmpty)
    "accepts a label without a footnote definition, which is text" in
      assert(check("citation-unresolved")("a.md" -> concept("type: T", "Up[^q4].")).isEmpty)
  }

  "source-incomplete" - {
    "reports each entry without a resource" in
      assert(
        check("source-incomplete")(
          "a.md" -> concept("type: T\nsources:\n  - resource: /b.md\n  - id: x\n  - text")
        ) == List(
          ("/a.md", Present(3), "`sources[1]` requires a `resource` field"),
          ("/a.md", Present(3), "`sources[2]` requires a `resource` field")
        )
      )
    "accepts complete entries" in
      assert(check("source-incomplete")("a.md" -> concept("type: T\nsources: { resource: all queries }")).isEmpty)
  }

  "source-duplicate-id" - {
    "reports an id that is used again" in
      assert(
        check("source-duplicate-id")(
          "a.md" -> concept("type: T\nsources:\n  - { id: x, resource: a }\n  - { id: x, resource: b }")
        ) == List(("/a.md", Present(3), "duplicate `sources[].id` value `x`"))
      )
    "accepts different ids, and entries without one" in
      assert(
        check("source-duplicate-id")(
          "a.md" -> concept("type: T\nsources:\n  - { id: x, resource: a }\n  - resource: b\n  - resource: c"),
          "b.md" -> concept("type: T\nsources:\n  - { id: x, resource: a }")
        ).isEmpty
      )
  }

  "concept-not-indexed" - {
    "reports a concept that no index lists" in
      assert(
        check("concept-not-indexed")(
          "guides/index.md"  -> "# Guides\n\n* [A](a.md)\n\nSee also [orders](orders.md).\n",
          "guides/a.md"      -> concept("type: T"),
          "guides/orders.md" -> concept("type: T")
        ) == List(("/guides/orders.md", Absent, "no index of the bundle links to this concept"))
      )
    "accepts an entry in any index of the bundle, at any level of a list" in
      assert(
        check("concept-not-indexed")(
          "index.md"        -> "* Group\n  * [B](/guides/b.md#x) - b\n* [A][a]\n\n[a]: guides/a.md\n",
          "guides/index.md" -> "# Guides\n",
          "guides/a.md"     -> concept("type: T"),
          "guides/b.md"     -> concept("type: T")
        ).isEmpty
      )
    "says nothing about a bundle without an index, or with one that cannot be read" in {
      assert(check("concept-not-indexed")("a.md" -> concept("type: T")).isEmpty)
      assert(
        check("concept-not-indexed")(
          "index.md"   -> "---\n- a\n---\n* [A](a.md)\n",
          "b/index.md" -> "# B\n",
          "a.md"       -> concept("type: T")
        ).isEmpty
      )
    }
  }

  "index-description-drift" - {
    def drift(description: String, entry: String) =
      check("index-description-drift")(
        "index.md" -> s"# A\n\n$entry\n",
        "a.md"     -> concept(s"type: T\ndescription: $description")
      )

    "reports an entry with another text, or with none" in {
      val expected = List(("/index.md", Present(3), "the entry for /a.md does not match its description"))
      assert(drift("The orders.", "* [A](a.md) - The customers.") == expected)
      assert(drift("The orders.", "* [A](a.md)") == expected)
      assert(drift("The orders.", "* [A](a.md) -") == expected)
    }
    "gives the description as a hint" in {
      val all = acme("index.md" -> "* [A](a.md)\n", "a.md" -> concept("type: T\ndescription: The orders."))
      assert(
        validate(all).ofRule(rule("index-description-drift")).map(_.hint) == Chunk(Present("Use: The orders."))
      )
    }
    "ignores the separator, letter case, spacing, line breaks and a full stop at the end" in {
      val entries = Chunk(
        "* [A](a.md) - The orders.",
        "- [A](a.md) — the  orders",
        "+ [A](a.md): The\n  orders.",
        "* [A](a.md \"Title\") – The orders"
      )
      assert(entries.forall(drift("The orders.", _).isEmpty))
    }
    "compares markup by its text" in {
      assert(drift("The `orders_` table, *daily*.", "* [A](a.md) - The `orders_` table, *daily*.").isEmpty)
      assert(drift("\"# 1 of the orders\"", "* [A](a.md) - # 1 of the orders").isEmpty)
    }
    "accepts a concept without a description" in
      assert(check("index-description-drift")("index.md" -> "* [A](a.md) - x\n", "a.md" -> concept("type: T")).isEmpty)
  }

  "license-invalid" - {
    def license(value: String) =
      check("license-invalid")("index.md" -> s"---\nlicense: $value\n---\n", "legal/LICENSE" -> "text")

    "reports a value that is neither an SPDX expression nor a file" in {
      assert(
        license("see the wiki") ==
          List(("/index.md", Present(2), "`license: see the wiki` is not an SPDX expression or a file in the bundle"))
      )
      val others =
        Chunk("/legal/GONE", "https://example.com", "MIT AND", "OR MIT", "(MIT", "MIT)", "()", "MIT Apache-2.0")
      assert(others.forall(license(_).length == 1))
    }
    "accepts an SPDX expression, a file and none" in {
      val values = Chunk(
        "CC-BY-4.0",
        "GPL-2.0-or-later WITH Classpath-exception-2.0",
        "MIT AND (Apache-2.0 OR LicenseRef-Acme)",
        "/legal/LICENSE",
        "legal/LICENSE"
      )
      assert(values.forall(license(_).isEmpty))
      assert(check("license-invalid")("index.md" -> "# x\n").isEmpty)
    }
  }

  "okf-version-unknown" - {
    "reports a version that the library does not know" in {
      assert(
        check("okf-version-unknown")("index.md" -> "---\nokf_version: \"0.9\"\n---\n") ==
          List(("/index.md", Present(2), "OKF version 0.9 is not known; read with best effort"))
      )
      assert(severity("okf-version-unknown") == Severity.Info)
    }
    "accepts the known versions and none" in
      assert(
        Chunk("okf_version: \"0.1\"", "okf_version: 0.2", "okf_version: \"0.3\"", "title: x").forall(line =>
          check("okf-version-unknown")("index.md" -> s"---\n$line\n---\n").isEmpty
        )
      )
  }

  "log-not-newest-first" - {
    "reports the first section that is newer than the one before it" in
      assert(
        check("log-not-newest-first")("a/log.md" -> "## 2026-01-02\n\n## 2026-01-03\n\n## 2026-01-04\n") ==
          List(("/a/log.md", Present(3), "`2026-01-02` comes before the newer `2026-01-03`"))
      )
    "accepts newest first, and equal dates" in
      assert(check("log-not-newest-first")("log.md" -> "## 2026-01-03\n\n## 2026-01-03\n\n## 2025-12-31\n").isEmpty)
  }

  "stray-markdown" - {
    "reports each stray" in {
      val all      = get(Knowledge(runningExample.bundles, Chunk(store("kb/notes.md"), store("a.md"))))
      val findings = validate(all).ofRule(rule("stray-markdown"))
      assert(findings.map(_.subject) == Chunk(store("a.md"), store("kb/notes.md")).map(FindingSubject.Stray(_)))
      assert(findings.forall(_.message == "the Markdown file belongs to no bundle"))
    }
    "says nothing when there is none" in
      assert(validate(runningExample).ofRule(rule("stray-markdown")).isEmpty)
  }
