package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

class ConformanceTests extends Test[Any]:

  private def findings(files: (String, String)*): List[(String, String, Maybe[Int])] =
    val report = Okf.validateAt(instant("2026-12-01T00:00:00Z"), acme(files*), Chunk(RuleSets.okfV03Conformance))
    report.findings.map(finding => (finding.rule.value, found(finding.subject.document).path, finding.line)).toList

  "RuleSets.okfV03Conformance" - {

    "has exactly the four rules of mission-control, and each is an error" in {
      assert(
        RuleSets.okfV03Conformance.rules.map(_.name.value) ==
          Chunk("frontmatter-invalid", "subindex-has-frontmatter", "log-has-frontmatter", "log-undated-section")
      )
      assert(RuleSets.okfV03Conformance.rules.forall(_.severity == Severity.Error))
    }

    "accepts a bundle with every kind of valid file" in
      assert(
        findings(
          "index.md"   -> "---\nokf_version: \"0.3\"\n---\n\n# Concepts\n\n* [A](a.md) - A.\n",
          "b/index.md" -> "# B\n\n* [C](c.md)\n",
          "log.md"     -> "# Log\n\n## 2026-12-01\n* **Update**: x\n\n### Detail\n\n## 2026-11-30\n* y\n",
          "a.md"       -> concept("type: Table\ntitle: A"),
          "b/c.md"     -> concept("type: Table")
        ).isEmpty
      )
  }

  "frontmatter-invalid" - {
    "reports a block that is not a mapping, in any Markdown file" in
      assert(
        findings(
          "index.md"  -> "---\n- a\n---\n",
          "notes.md"  -> "---\n- a\n---\n",
          "orders.md" -> concept("type: Table"),
          "README.md" -> "---\ntitle: x\nb: [1\n---\n"
        ) == List(
          ("frontmatter-invalid", "/README.md", Present(3)),
          ("frontmatter-invalid", "/index.md", Present(2)),
          ("frontmatter-invalid", "/notes.md", Present(2))
        )
      )
    "reports a document that cannot be read at all" in
      assert(findings("big.md" -> "x" * (16 * 1024 * 1024 + 1)) == List(("frontmatter-invalid", "/big.md", Absent)))
    "reports one finding for a log or a sub-index that cannot be read" in
      assert(
        findings("log.md" -> "---\n- a\n---\n## x\n", "a/index.md" -> "---\n- a\n---\n").map((rule, _, _) => rule) ==
          List("frontmatter-invalid", "frontmatter-invalid")
      )
  }

  "subindex-has-frontmatter" - {
    "reports a sub-index with a block, even an empty one" in
      assert(
        findings("a/index.md" -> "---\ntitle: A\n---\n\n# A\n", "b/index.md" -> "---\n---\n\n# B\n") == List(
          ("subindex-has-frontmatter", "/a/index.md", Present(1)),
          ("subindex-has-frontmatter", "/b/index.md", Present(1))
        )
      )
    "accepts frontmatter in the root index" in
      assert(findings("index.md" -> "---\ntitle: A\nx-a: 1\n---\n\n# A\n").isEmpty)
  }

  "log-has-frontmatter" - {
    "reports a log with a block at any level" in
      assert(
        findings("log.md" -> "---\ntype: Log\n---\n\n# Log\n", "a/log.md" -> "---\ntitle: A\n---\n") == List(
          ("log-has-frontmatter", "/a/log.md", Present(1)),
          ("log-has-frontmatter", "/log.md", Present(1))
        )
      )
  }

  "log-undated-section" - {
    "reports a heading that is not a real date, with its line" in
      assert(
        findings("log.md" -> "# Log\n\n## 2026-02-30\n* x\n\n## Unreleased\n\n## 2026-2-3\n\n## 2026-01-01 notes\n") ==
          List(3, 6, 8, 10).map(line => ("log-undated-section", "/log.md", Present(line)))
      )
    "looks at headings only, and only in logs" in
      assert(
        findings(
          "log.md"  -> "# Log\n\n```\n## x\n```\n\n### Notes\n",
          "note.md" -> concept("type: Note", "## Not a date")
        ).isEmpty
      )
  }

  "the rule set tolerates" - {
    "a Markdown file without frontmatter or without a type" in
      assert(
        findings("README.md" -> "# Read me\n", "x.md" -> "---\ntitle: x\n---\n", "a.md" -> concept("type: T")).isEmpty
      )
    "unknown keys, unknown types, broken links and a missing index" in
      assert(findings("a.md" -> concept("type: Playbook\nowner: x\nstatus: odd", "[x](gone.md)")).isEmpty)
    "a root index with prose and no sections" in
      assert(findings("index.md" -> "---\nokf_version: \"0.3\"\n---\n\nOnly prose, with no headed section.\n").isEmpty)
  }
