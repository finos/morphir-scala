package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

class ValidationTests extends Test[Any]:

  private val noon = instant("2026-12-01T12:00:00Z")

  private def in(path: String): DocKey = key("acme", path)

  /** A rule set with one rule that reports the same issues for any input. */
  private def constant(name: String, severity: Severity, issues: Issue*): RuleSet =
    RuleSet(name, Chunk(Rule(rule(name), severity, _ => Chunk.from(issues))))

  private def run(ruleSets: Chunk[RuleSet], config: ValidationConfig = ValidationConfig.empty): Report =
    Okf.validateAt(noon, runningExample, ruleSets, config)

  private def names(report: Report): List[String] = report.findings.map(_.rule.value).toList

  "RuleName" - {
    "accepts kebab case" in
      assert(Chunk("a", "link-broken", "okf-v02-2").forall(RuleName.parse(_).isSuccess))
    "rejects any other text with an error that names it" in {
      val rejected = Chunk("Not Kebab", "", "-a", "a-", "a--b", "a_b", "A", "é")
      assert(rejected.map(RuleName.parse(_).failure) == rejected.map(text => Present(OkfError.InvalidRuleName(text))))
      assert(OkfError.InvalidRuleName("Not Kebab").show.contains("`Not Kebab`"))
    }
  }

  "a finding" - {
    "has the severity and the name of its rule, and the parts of its issue" in {
      val issue  = Issue.at(in("/orders.md"), "message", Present(3), Present("hint"))
      val report = run(Chunk(constant("a-rule", Severity.Info, issue)))
      assert(
        report.findings == Chunk(
          Finding(
            Severity.Info,
            rule("a-rule"),
            FindingSubject.Document(in("/orders.md")),
            Present(3),
            "message",
            Present("hint")
          )
        )
      )
    }
    "can be about each kind of subject" in {
      val subjects = Chunk(
        FindingSubject.Configuration,
        FindingSubject.Pack("rules/a.yaml"),
        FindingSubject.Profile("kb"),
        FindingSubject.Document(in("/a.md")),
        FindingSubject.Stray(store("kb/x.md"))
      )
      assert(subjects.map(_.bundle) == Chunk(Absent, Absent, Absent, Present(label("acme")), Absent))
      assert(subjects.map(_.document) == Chunk(Absent, Absent, Absent, Present(in("/a.md")), Absent))
    }
  }

  "findings" - {

    val inOrder = Chunk(
      (Severity.Error, FindingSubject.Stray(store("a.md")), Absent, "a", "a"),
      (Severity.Warning, FindingSubject.Configuration, Absent, "a", "a"),
      (Severity.Warning, FindingSubject.Pack("a.yaml"), Present(9), "a", "a"),
      (Severity.Warning, FindingSubject.Pack("b.yaml"), Absent, "a", "a"),
      (Severity.Warning, FindingSubject.Profile("a"), Absent, "a", "a"),
      (Severity.Warning, FindingSubject.Profile("b"), Absent, "a", "a"),
      (Severity.Warning, FindingSubject.Document(key("a", "/b.md")), Absent, "a", "a"),
      (Severity.Warning, FindingSubject.Document(key("b", "/a.md")), Absent, "z", "z"),
      (Severity.Warning, FindingSubject.Document(key("b", "/a.md")), Present(2), "z", "z"),
      (Severity.Warning, FindingSubject.Document(key("b", "/a.md")), Present(10), "a", "z"),
      (Severity.Warning, FindingSubject.Document(key("b", "/a.md")), Present(10), "b", "a"),
      (Severity.Warning, FindingSubject.Document(key("b", "/a.md")), Present(10), "b", "b"),
      (Severity.Warning, FindingSubject.Stray(store("a.md")), Absent, "a", "a"),
      (Severity.Warning, FindingSubject.Stray(store("b.md")), Absent, "a", "a"),
      (Severity.Info, FindingSubject.Configuration, Absent, "a", "a")
    ).map((severity, subject, line, name, message) => Finding(severity, rule(name), subject, line, message))

    "sort by severity, subject, line, rule and message" in {
      assert(Report(inOrder.reverse).findings == inOrder)
      assert(Report(Chunk.from(scala.util.Random(7).shuffle(inOrder.toList))).findings == inOrder)
    }
    "are equal and in the same order for the same input" in {
      val ruleSets = Chunk(
        constant("b", Severity.Warning, Issue.at(in("/b.md"), "b"), Issue.at(in("/a.md"), "b")),
        constant("a", Severity.Warning, Issue.at(in("/b.md"), "a"))
      )
      val first = run(ruleSets)
      assert(first == run(ruleSets))
      assert(first.findings.map(_.message) == Chunk("b", "a", "b"))
    }
  }

  "a rule" - {
    "that a caller adds runs with the others, and reads the context" in {
      val decisions = acme(
        "a.md" -> concept("type: Decision\nid: 1", "[b](b.md)"),
        "b.md" -> concept("type: Decision"),
        "c.md" -> concept("type: Note")
      )
      val noId = Rule(
        rule("decision-no-id"),
        Severity.Error,
        context =>
          context.knowledge.concepts.collect {
            case (placed, concept)
                if concept.frontmatter.`type` == Present("Decision") &&
                  !concept.frontmatter.extensions.contains("id") =>
              val linked = context.graph.backlinks(placed.key(concept)).length
              Issue.at(placed.key(concept), s"no id, and $linked links at ${context.now}")
          }
      )
      val report = Okf.validateAt(
        noon,
        decisions,
        Chunk(constant("other", Severity.Error, Issue.at(in("/c.md"), "x")), RuleSet("own", Chunk(noId)))
      )
      assert(
        report.findings.map(finding => (finding.rule.value, finding.subject.document, finding.message)) == Chunk(
          ("decision-no-id", Present(in("/b.md")), s"no id, and 1 links at $noon"),
          ("other", Present(in("/c.md")), "x")
        )
      )
    }
    "can run on one bundle with the graph of all of them" in {
      val perBundle = Rule(
        rule("links"),
        Severity.Info,
        context =>
          context.knowledge.concepts.map((placed, concept) =>
            Issue.at(placed.key(concept), s"${context.graph.backlinks(placed.key(concept)).length}")
          )
      )
      val shared = perBundle.copy(check = context =>
        val only = get(Knowledge(context.knowledge.bundle(label("shared")).toChunk))
        perBundle.check(context.copy(knowledge = only)))
      val report = run(Chunk(RuleSet("scoped", Chunk(shared))))
      assert(report.findings.map(finding => (finding.subject, finding.message)) ==
        Chunk((FindingSubject.Document(key("shared", "/glossary.md")), "1")))
    }
  }

  "ValidationConfig" - {

    val broken = constant("link-broken", Severity.Warning, Issue.at(in("/a.md"), "x"))

    "changes the severity of a rule" in {
      val report = run(Chunk(broken), ValidationConfig(severities = Map(rule("link-broken") -> Severity.Error)))
      assert(report.findings.map(_.severity) == Chunk(Severity.Error))
    }
    "turns a rule off, so that its check does not run" in {
      val throwing = RuleSet("x", Chunk(Rule(rule("thrower"), Severity.Error, _ => throw IllegalStateException("ran"))))
      val report   = run(Chunk(broken, throwing), ValidationConfig(disabled = Set(rule("thrower"))))
      assert(names(report) == List("link-broken"))
    }
    "with a name that no rule has gives one finding" in {
      val config = ValidationConfig(Map(rule("link-broke") -> Severity.Error), Set(rule("link-broke")))
      val report = run(Chunk(broken), config)
      assert(names(report) == List("validation-config-unknown-rule", "link-broken"))
      assert(report.findings(0).severity == Severity.Warning)
      assert(report.findings(0).subject == FindingSubject.Configuration)
      assert(report.findings(0).message.contains("`link-broke`"))
    }
    "knows a rule that is turned off" in
      assert(run(Chunk(broken), ValidationConfig(disabled = Set(rule("link-broken")))).findings.isEmpty)
    "applies to the rules of the engine" in {
      val unknown = rule("validation-config-unknown-rule")
      val off     = ValidationConfig(disabled = Set(unknown, rule("link-broke")))
      val raised  = ValidationConfig(Map(unknown -> Severity.Error), Set(rule("link-broke")))
      assert(run(Chunk.empty, off).findings.isEmpty)
      assert(run(Chunk.empty, raised).findings.map(_.severity) == Chunk(Severity.Error))
    }
    "gives the options to the rules" in {
      val orphans = RuleSet(
        "orphans",
        Chunk(
          Rule(
            rule("orphan"),
            Severity.Info,
            context => context.graph.orphans(context.options.countIndexLinks).map(Issue.at(_, "nothing links to it"))
          )
        )
      )
      val example                    = acme("index.md" -> "* [A](a.md)\n", "a.md" -> concept("type: T"))
      def count(options: OkfOptions) =
        Okf.validateAt(noon, example, Chunk(orphans), ValidationConfig(options = options)).findings.length
      assert(count(OkfOptions()) == 1)
      assert(count(OkfOptions(countIndexLinks = true)) == 0)
    }
  }

  "Report" - {

    def finding(severity: Severity, subject: FindingSubject): Finding =
      Finding(severity, rule("a"), subject, Absent, "x")

    val onA      = finding(Severity.Error, FindingSubject.Document(in("/a.md")))
    val onB      = finding(Severity.Warning, FindingSubject.Document(in("/b.md")))
    val onConfig = finding(Severity.Warning, FindingSubject.Configuration)

    "counts, and fails on an error, or on a warning in strict mode" in {
      val warnings = Report(Chunk(onB, onConfig))
      assert(warnings.count(Severity.Warning) == 2)
      assert(warnings.count(Severity.Error) == 0)
      assert(!warnings.fails())
      assert(warnings.fails(strict = true))
      assert(Report(Chunk(onA)).fails())
      assert(!Report(Chunk(finding(Severity.Info, FindingSubject.Configuration))).fails(strict = true))
    }
    "restricted to documents keeps the findings that are not about a document" in {
      val restricted = Report(Chunk(onA, onB, onConfig)).restrict(Chunk(in("/b.md")))
      assert(restricted.findings == Chunk(onConfig, onB))
      assert(restricted.count(Severity.Warning) == 2)
      assert(!restricted.fails())
      val others = Chunk(FindingSubject.Pack("p"), FindingSubject.Profile("p"), FindingSubject.Stray(store("x.md")))
        .map(finding(Severity.Warning, _))
      assert(Report(others).restrict(Chunk.empty).findings == others)
    }
    "merged with others keeps the order, and each finding once" in {
      val merged = Report.merge(Chunk(Report(Chunk(onB, onConfig)), Report(Chunk(onA, onConfig)), Report(Chunk.empty)))
      assert(merged.findings == Chunk(onA, onConfig, onB))
    }
    "gives the findings of one rule" in
      assert(
        run(Chunk(constant("a", Severity.Info, Issue.at(in("/a.md"), "x")), constant("b", Severity.Info)))
          .ofRule(rule("a")).length == 1
      )
  }

  "the time" - {

    val clock = RuleSet(
      "clock",
      Chunk(Rule(rule("now"), Severity.Info, context => Chunk(Issue.at(in("/a.md"), context.now.toString))))
    )

    "is the given instant for validateAt" in
      assert(run(Chunk(clock)).findings.map(_.message) == Chunk(noon.toString))
    "comes from the clock effect for validate" in {
      val september = instant("2026-09-01T00:00:00Z")
      Clock.withTimeControl { control =>
        control.set(september).andThen {
          Okf.validate(runningExample, Chunk(clock)).map(report =>
            assert(report.findings.map(_.message) == Chunk(september.toString))
          )
        }
      }
    }
  }

  "Vocabulary" - {
    val acme  = label("acme")
    val other = label("other")

    "knows the OKF keys and the x- keys" in {
      assert(Chunk("type", "usage_window", "attester", "x-acme-owner").forall(Vocabulary.okf.knows(acme, _)))
      assert(Chunk("okf_version", "license", "x-domain").forall(Vocabulary.okf.knowsBundleKey))
      assert(!Vocabulary.okf.knows(acme, "okf_version"))
      assert(!Vocabulary.okf.knowsBundleKey("type"))
    }
    "can know a key in one bundle only" in {
      val scoped =
        Vocabulary.okf.withKeys(acme, Chunk(KeyDefinition("owner"))).withKeys(acme, Chunk(KeyDefinition("id")))
      assert(scoped.knows(acme, "owner") && scoped.knows(acme, "id"))
      assert(!scoped.knows(other, "owner"))
    }
    "can know a key in every bundle" in {
      val extended = Vocabulary.okf.withKeys(Chunk(KeyDefinition("owner")), Chunk(KeyDefinition("intent")))
      assert(extended.knows(acme, "owner") && extended.knows(other, "owner"))
      assert(extended.knowsBundleKey("intent") && !extended.knowsBundleKey("owner"))
    }
  }
