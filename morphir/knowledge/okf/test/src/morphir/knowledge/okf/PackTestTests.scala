package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*
import morphir.knowledge.okf.PackFixtures.*

class PackTestTests extends Test[Any]:

  private val needsOwner: RuleName = rule("decision-needs-owner")

  /** A pack with one test case that expects these findings of `decision-needs-owner`. */
  private def expecting(expected: String*): RulePack =
    val rows = expected.map(row => s"      - { rule: decision-needs-owner, $row }\n").mkString
    pack(
      "pack: p\nrules:\n  - name: decision-needs-owner\n    select: { type: Decision }\n    require: { fields: [owner] }\n" +
        s"tests:\n  - fixture: f\n    expect:\n$rows"
    )

  private def finding(path: String, line: Maybe[Int] = Absent, name: RuleName = needsOwner): Finding =
    Finding(Severity.Error, name, FindingSubject.Document(key("f", path)), line, "x")

  private def compare(pack: RulePack, findings: Finding*): TestOutcome =
    pack.tests(0).compare(pack, Chunk.from(findings))

  private def expected(path: String, line: Maybe[Int] = Absent): ExpectedFinding =
    ExpectedFinding(needsOwner, path, line)

  private val passed: TestOutcome = TestOutcome(Chunk.empty, Chunk.empty)

  "PackTest.compare" - {
    "accepts any line for an expectation without one" in {
      val outcome =
        compare(expecting("path: /decisions/0001.md"), finding("/decisions/0001.md", Present(3)))
      assert(outcome == passed)
      assert(outcome.passed)
    }
    "wants the line that an expectation has" in {
      val outcome = compare(expecting("path: /a.md, line: 2"), finding("/a.md", Present(3)))
      assert(outcome ==
        TestOutcome(Chunk(expected("/a.md", Present(2))), Chunk(expected("/a.md", Present(3)))))
      assert(!outcome.passed)
      assert(compare(expecting("path: /a.md, line: 2"), finding("/a.md")).missing.length == 1)
    }
    "lists an expectation that no finding meets" in
      assert(compare(expecting("path: /a.md", "path: /b.md"), finding("/a.md")) ==
        TestOutcome(Chunk(expected("/b.md")), Chunk.empty))
    "uses each finding one time" in {
      assert(compare(expecting("path: /a.md", "path: /a.md"), finding("/a.md", Present(1))) ==
        TestOutcome(Chunk(expected("/a.md")), Chunk.empty))
      assert(compare(expecting("path: /a.md"), finding("/a.md", Present(1)), finding("/a.md", Present(2))) ==
        TestOutcome(Chunk.empty, Chunk(expected("/a.md", Present(2)))))
    }
    "keeps a finding for the expectation that has its line" in
      assert(
        compare(
          expecting("path: /a.md", "path: /a.md, line: 1"),
          finding("/a.md", Present(1)),
          finding("/a.md", Present(2))
        ) == passed
      )
    "counts only the rules of the pack, and only findings about documents" in
      assert(
        compare(
          expecting("path: /a.md"),
          finding("/a.md"),
          finding("/a.md", Present(1), rule("concept-missing-title")),
          finding("/a.md").copy(subject = FindingSubject.Configuration)
        ) == passed
      )
    "compares the run of a fixture" in {
      val example                       = pack(specExample)
      def run(files: (String, String)*) =
        val report =
          Okf.validateAt(
            Instant.Epoch,
            acme(files*),
            Chunk(RuleSets.advisory),
            profiles = Chunk(example.profile)
          )
        example.tests(0).compare(example, report.findings)
      val missingOwner = "decisions/0001.md" -> concept("type: Decision\nstatus: draft")
      assert(run(missingOwner) == passed)
      assert(run("decisions/0001.md" -> concept("type: Decision\nstatus: draft\nowner: data")).missing ==
        Chunk(expected("/decisions/0001.md")))
      assert(run(missingOwner, "b.md" -> concept("type: Decision\nstatus: draft")).unexpected ==
        Chunk(expected("/b.md")))
    }
  }

  "PackTest.fixturePath" - {
    "is relative to the file of the pack" in {
      val cases = Chunk(
        ("rules/team.yaml", "fixtures/a", "rules/fixtures/a"),
        ("team.yaml", "./fixtures/a/", "fixtures/a"),
        ("rules/team.yaml", "../fixtures/a", "fixtures/a"),
        ("../rules/team.yaml", "fixtures/a", "../rules/fixtures/a"),
        ("/work/rules/team.yaml", "fixtures/a", "/work/rules/fixtures/a"),
        ("rules\\team.yaml", "fixtures\\a", "rules/fixtures/a"),
        ("rules/team.yaml", "/fixtures/a", "/fixtures/a"),
        ("rules/team.yaml", "..", ".")
      )
      assert(cases.map((origin, fixture, _) => PackTest(fixture, Chunk.empty, 1).fixturePath(packOrigin(origin))) ==
        cases.map((_, _, path) => path))
    }
  }
