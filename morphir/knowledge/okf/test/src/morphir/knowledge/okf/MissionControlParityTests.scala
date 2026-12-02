package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.{get, instant, label, rule}
import morphir.knowledge.okf.PackFixtures.packOrigin

/**
 * The 34 rule-pack tests of moonrockz/mission-control v0.3.0, ported from `pkgs/okf/packs/`.
 *
 * Each group has the name of its source file, and each case has the name of its source test. The inputs and the
 * expected rule names, subjects, lines, counts and messages are those of the source. A case can only differ in how it
 * asks:
 *   - `RulePlan::rule(name)` is `forBundle(design).rule(name)` when the source has a layer for the bundle `design`,
 *     because a plan has the rules of each bundle here.
 *   - `RulePlan::issues()` is `findings`, which also have a severity.
 *   - `@okf.discover` is a [[Knowledge]] with the labels and the roots that it finds. A bundle at the root of the store
 *     has the label `.`.
 *
 * Do not change an expectation here to make a case pass. Every case has the result of its source.
 */
class MissionControlParityTests extends Test[Any]:

  private val epoch: Instant = instant("1970-01-01T00:00:00Z")

  private val rootIndex: String = "---\nokf_version: \"0.3\"\n---\n"

  // Helpers of packs_test.mbt.

  private val example: String =
    """pack: team-decisions
      |vocabulary:
      |  - key: owner
      |    description: The team that owns the decision
      |rules:
      |  - name: decision-needs-owner
      |    severity: error
      |    select: { type: Decision }
      |    require: { fields: [owner, status] }
      |  - name: unique-decision-titles
      |    select: { type: Decision }
      |    unique: title
      |tests:
      |  - fixture: fixtures/missing-owner
      |    expect:
      |      - { rule: decision-needs-owner, path: /decisions/0001.md }
      |""".stripMargin

  private val origin: PackOrigin = packOrigin("rules/decisions.yaml")

  private def parse(text: String): RulePack = get(RulePack.parse(origin, text))

  private def refusal(text: String): Maybe[(Int, PackProblem)] =
    RulePack.parse(origin, text).failure.map(error => (error.line, error.problem))

  private def oneRule(body: String): String = s"pack: p\nrules:\n  - name: r\n$body"

  // Helpers of checks_test.mbt.

  private def bundle(name: String, root: String, files: (String, String)*): Placed =
    Placed(label(name), get(StorePath.parse(root)), get(Bundle.parse(name, files.toMap)))

  private def knowledge(files: (String, String)*): Knowledge =
    get(Knowledge(Chunk(bundle(".", "", files :+ ("index.md" -> rootIndex)*))))

  private def decision(fields: String, body: String = ""): String = s"---\ntype: Decision\n$fields---\n$body"

  private def validate(knowledge: Knowledge, ruleSets: Chunk[RuleSet], profiles: Profile*): Report =
    Okf.validateAt(epoch, knowledge, ruleSets, profiles = Chunk.from(profiles))

  /** The findings of the pack rules, as `rule path` texts. */
  private def packFindings(packText: String, files: (String, String)*): List[String] =
    val pack  = parse(packText)
    val names = pack.rules.map(_.name)
    validate(knowledge(files*), Chunk.empty, pack.profile).findings
      .filter(finding => names.contains(finding.rule))
      .map(finding => s"${finding.rule.value} ${finding.subject.document.map(_.path).getOrElse("")}")
      .toList

  // Helpers of layers_test.mbt.

  private def packSource(path: String, text: String): RuleSource =
    RuleSource.FromPack(PackLoad.read(packOrigin(path), text))

  private val house: String =
    """pack: house
      |rules:
      |  - name: decision-needs-owner
      |    severity: error
      |    select: { type: Decision }
      |    require: { fields: [owner] }
      |  - name: decision-needs-context
      |    severity: warn
      |    overridable: true
      |    select: { type: Decision }
      |    section: Context
      |""".stripMargin

  private def root(overridable: RuleName*): PolicyLayer =
    PolicyLayer(sources = Chunk(packSource("rules/house.yaml", house)), overridable = Chunk.from(overridable))

  private val design: BundleLabel = label("design")

  private val ruleOverrideRefused: RuleName = rule("rule-override-refused")
  private val ruleDisabled: RuleName        = rule("rule-disabled")
  private val rulePackInvalid: RuleName     = rule("rule-pack-invalid")

  private def messages(plan: RulePlan, name: RuleName): Chunk[String] =
    plan.findings.filter(_.rule == name).map(_.message)

  private def planned(plan: RulePlan, name: String): PlannedRule =
    plan.forBundle(design).rule(rule(name)).getOrElse(throw IllegalStateException(s"the plan has no rule $name"))

  "packs_test.mbt" - {

    "the example pack parses" in {
      val pack = parse(example)
      assert(pack.name == "team-decisions")
      assert(pack.vocabulary.length == 1)
      assert(pack.rules.length == 2)
      assert(pack.tests.length == 1)
      val first = pack.rules(0)
      assert(first.name.value == "decision-needs-owner")
      assert(first.severity == Severity.Error)
      assert(first.line == 6)
      assert(!first.overridable)
      assert(first.check.isInstanceOf[PackCheck.Require])
      val testCase = pack.tests(0)
      assert(testCase.fixture == "fixtures/missing-owner")
      assert(testCase.expect.length == 1)
    }

    "a rule without a severity is a warning" in
      assert(parse(oneRule("    section: Context\n")).rules(0).severity == Severity.Warning)

    "severities: error, warn and info" in {
      Chunk("error" -> Severity.Error, "warn" -> Severity.Warning, "info" -> Severity.Info).foreach {
        (text, severity) =>
          val pack = parse(oneRule(s"    severity: $text\n    section: Context\n"))
          assert(pack.rules(0).severity == severity)
      }
      assert(refusal(oneRule("    severity: loud\n    section: Context\n")) ==
        Present((4, PackProblem.InvalidSeverity("loud"))))
    }

    "rule names are kebab case and unique in a pack" in {
      assert(refusal("pack: p\nrules:\n  - name: Decision_Owner\n    section: A\n") ==
        Present((3, PackProblem.InvalidRuleName("Decision_Owner"))))
      assert(refusal("pack: p\nrules:\n  - name: a\n    section: A\n  - name: a\n    section: B\n") ==
        Present((5, PackProblem.DuplicateRule(rule("a")))))
      assert(refusal("pack: p\nrules:\n  - section: A\n") == Present((3, PackProblem.MissingKey("name"))))
    }

    "unknown keys name the key and its line" in {
      assert(refusal(oneRule("    requires: { fields: [owner] }\n")) ==
        Present((4, PackProblem.UnknownKey("requires"))))
      assert(refusal("pack: p\nrulez: []\n") == Present((2, PackProblem.UnknownKey("rulez"))))
    }

    "each rule has exactly one check" in {
      assert(refusal(oneRule("    severity: warn\n")) == Present((3, PackProblem.NoCheck(rule("r")))))
      assert(refusal(oneRule("    require: { fields: [owner] }\n    unique: title\n")) ==
        Present((3, PackProblem.SeveralChecks(rule("r"), Chunk("require", "unique")))))
      assert(refusal(oneRule("    field: status\n")) == Present((3, PackProblem.IncompleteOneOf(rule("r")))))
      assert(refusal(oneRule("    one-of: [a]\n")) == Present((3, PackProblem.IncompleteOneOf(rule("r")))))
    }

    "link counts are whole numbers and min is at most max" in {
      def range(body: String): Maybe[(Int, Maybe[Int])] =
        parse(oneRule(body)).rules(0).check match
          case PackCheck.Links(_, min, max) => Present((min, max))
          case _                            => Absent
      assert(range("    links: { to: { type: Intent } }\n") == Present((1, Absent)))
      assert(range("    links: { to: { type: Intent }, min: 2, max: 2 }\n") == Present((2, Present(2))))
      assert(refusal(oneRule("    links: { to: { type: Intent }, min: 3, max: 2 }\n")) ==
        Present((4, PackProblem.InvalidRange(rule("r")))))
      assert(refusal(oneRule("    links: { to: { type: Intent }, min: -1 }\n")) ==
        Present((4, PackProblem.InvalidCount("min", "-1"))))
    }

    "selectors map to filters" in {
      val pack = parse(
        oneRule(
          "    select: { type: Decision, status: accepted, tag: api, bundle: design, owner: platform }\n    section: Context\n"
        )
      )
      val filters = pack.rules(0).selector.filters
      assert(filters.length == 5)
      assert(filters(0).isInstanceOf[Filter.TypeIs])
      assert(filters(1).isInstanceOf[Filter.StatusIs])
      assert(filters(2) == Filter.HasTag("api"))
      assert(filters(3).isInstanceOf[Filter.InBundle])
      assert(filters(4) == Filter.FieldIs(PackFixtures.field("owner"), "platform"))
      assert(refusal(oneRule("    select: { bundle: \"a//b\" }\n    section: A\n")) ==
        Present((4, PackProblem.InvalidSelectorValue("bundle", "a//b"))))
    }

    "texts, shapes and YAML errors" in {
      assert(refusal("") == Present((1, PackProblem.Empty)))
      assert(refusal("- a\n") == Present((1, PackProblem.WrongShape("the pack", "a mapping"))))
      assert(refusal("rules: []\n") == Present((1, PackProblem.MissingKey("pack"))))
      assert(refusal("pack: \"  \"\n") == Present((1, PackProblem.BlankText("pack"))))
      assert(refusal("pack: p\nrules: oops\n") == Present((2, PackProblem.WrongShape("rules", "a list"))))
      assert(refusal("pack: [unclosed\n").exists((_, problem) => problem.isInstanceOf[PackProblem.InvalidYaml]))
      assert(refusal(oneRule("    overridable: yes\n    section: A\n")) ==
        Present((4, PackProblem.WrongShape("overridable", "true or false"))))
      assert(refusal("pack: p\ntests:\n  - fixture: f\n    expect:\n      - { rule: r, path: \"../x.md\" }\n") ==
        Present((5, PackProblem.InvalidBundlePath("../x.md"))))
    }

    "replaces and overridable are read" in {
      val pack =
        parse(oneRule("    replaces: decision-needs-owner\n    overridable: true\n    section: A\n"))
      assert(pack.rules(0).overridable)
      assert(pack.rules(0).replaces.map(_.value) == Present("decision-needs-owner"))
    }

    "a pack origin is not blank" in assert(PackOrigin.parse(" ").isFailure)
  }

  "checks_test.mbt" - {

    "required fields: one finding for each missing field" in {
      val found = packFindings(
        oneRule(
          "    severity: error\n    select: { type: Decision }\n    require: { fields: [owner, status] }\n"
        ),
        "decisions/0001.md" -> decision("status: accepted\n"),
        "decisions/0002.md" -> decision("status: accepted\nowner: platform\n"),
        "decisions/0003.md" -> decision("owner: \"\"\n"),
        "notes/n.md"        -> "---\ntype: Note\n---\n"
      )
      assert(found == List("r /decisions/0001.md", "r /decisions/0003.md", "r /decisions/0003.md"))
    }

    "allowed values ignore letter case" in {
      val found = packFindings(
        oneRule("    select: { type: Decision }\n    field: status\n    one-of: [proposed, accepted]\n"),
        "a.md" -> decision("status: Accepted\n"),
        "b.md" -> decision("status: rejected\n"),
        "c.md" -> decision("")
      )
      assert(found == List("r /b.md"))
    }

    "required links count the matching documents" in {
      val found = packFindings(
        oneRule("    select: { type: Decision }\n    links: { to: { type: Intent }, min: 1, max: 1 }\n"),
        "intents/i1.md" -> "---\ntype: Intent\n---\n",
        "intents/i2.md" -> "---\ntype: Intent\n---\n",
        "notes/n.md"    -> "---\ntype: Note\n---\n",
        "none.md"       -> decision("", "See [note](/notes/n.md).\n"),
        "one.md"        -> decision("", "See [i1](/intents/i1.md) and [again](/intents/i1.md).\n"),
        "two.md"        -> decision("", "See [i1](/intents/i1.md) and [i2](/intents/i2.md).\n")
      )
      assert(found == List("r /none.md", "r /two.md"))
    }

    "unique values report every document of a group" in {
      val found = packFindings(
        oneRule("    select: { type: Decision }\n    unique: title\n"),
        "a.md" -> decision("title: Use YAML\n"),
        "b.md" -> decision("title: use yaml\n"),
        "c.md" -> decision("title: Use TOML\n")
      )
      assert(found == List("r /a.md", "r /b.md"))
    }

    "required sections" in {
      val found = packFindings(
        oneRule("    select: { type: Decision }\n    section: Consequences\n"),
        "a.md" -> decision("", "# A\n\n## Consequences\n\nNone.\n"),
        "b.md" -> decision("", "# B\n\n## Context\n")
      )
      assert(found == List("r /b.md"))
    }

    "a rule without a selector applies to every concept" in {
      val found = packFindings(
        oneRule("    section: Context\n"),
        "a.md"      -> decision(""),
        "n.md"      -> "---\ntype: Note\n---\n",
        "readme.md" -> "No frontmatter.\n"
      )
      assert(found == List("r /a.md", "r /n.md"))
    }

    "a pack vocabulary key is known" in {
      val all = knowledge("decisions/0001.md" -> decision("owner: platform\nstatus: accepted\n"))
      def unknown(profiles: Profile*): Boolean =
        validate(all, Chunk(RuleSets.advisory), profiles*).findings.exists(finding =>
          finding.rule.value == "frontmatter-unknown-key" && finding.message.contains("owner")
        )
      assert(unknown())
      assert(!unknown(parse(example).profile))
    }

    "a value repeated in one document is not a duplicate" in {
      val found = packFindings(
        oneRule("    select: { type: Decision }\n    unique: tags\n"),
        "a.md" -> decision("tags: [Auth, auth]\n"),
        "b.md" -> decision("tags: [other]\n")
      )
      assert(found == Nil)
    }

    "a bundle layer rule selects only from its bundle" in {
      val all = get(
        Knowledge(
          Chunk(
            bundle("design", "design", "index.md" -> rootIndex, "a.md" -> decision("title: X\n")),
            bundle("ops", "ops", "index.md"       -> rootIndex, "b.md" -> decision("title: X\n"))
          )
        )
      )
      val pack = packSource("rules/decisions.yaml", oneRule("    select: { type: Decision }\n    unique: title\n"))
      val plan = RulePlan.merge(Chunk.empty, PolicyLayer(), Chunk(RuleLayer.ForBundle(design, Chunk(pack))))
      assert(Okf.validateAt(epoch, all, plan).ofRule(rule("r")).length == 0)
      // The same pack in the configuration sees both bundles.
      val both  = RulePlan.merge(Chunk.empty, PolicyLayer(sources = Chunk(pack)), Chunk.empty)
      val found = Okf.validateAt(epoch, all, both).ofRule(rule("r")).map(_.message)
      assert(found.length == 2)
      assert(found(0).contains("ops:/b.md"))
    }
  }

  "layers_test.mbt" - {

    "a layer can raise a severity" in {
      val raised = RuleLayer.ForBundle(design, severities = Chunk(rule("decision-needs-context") -> Severity.Error))
      val plan   = RulePlan.merge(Chunk.empty, root(), Chunk(raised))
      assert(planned(plan, "decision-needs-context").severity == Severity.Error)
      assert(planned(plan, "decision-needs-context").severityLayer == Present(LayerOrigin.BundleLayer(design)))
      assert(messages(plan, ruleOverrideRefused) == Chunk.empty)
    }

    "a layer cannot lower a rule that is not overridable" in {
      val lowered = RuleLayer.ForBundle(design, severities = Chunk(rule("decision-needs-owner") -> Severity.Warning))
      val plan    = RulePlan.merge(Chunk.empty, root(), Chunk(lowered))
      assert(planned(plan, "decision-needs-owner").severity == Severity.Error)
      assert(
        messages(plan, ruleOverrideRefused) == Chunk(
          "the bundle design cannot lower `decision-needs-owner` from error to warn: the configuration does not mark it as overridable"
        )
      )
    }

    "a layer can lower and turn off an overridable rule" in {
      val lowered = RuleLayer.CommandLine(severities = Chunk(rule("decision-needs-context") -> Severity.Info))
      val plan    = RulePlan.merge(Chunk.empty, root(), Chunk(lowered))
      assert(planned(plan, "decision-needs-context").severity == Severity.Info)
      val off = RulePlan.merge(
        Chunk.empty,
        root(),
        Chunk(RuleLayer.ForBundle(design, disabled = Chunk(rule("decision-needs-context"))))
      )
      assert(!planned(off, "decision-needs-context").isActive)
      assert(planned(off, "decision-needs-context").disabledBy == Present(LayerOrigin.BundleLayer(design)))
      assert(messages(off, ruleDisabled) == Chunk("the bundle design turns off `decision-needs-context`"))
    }

    "the configuration marks a rule as overridable" in {
      val off     = Chunk(RuleLayer.ForBundle(design, disabled = Chunk(rule("decision-needs-owner"))))
      val refused = RulePlan.merge(Chunk.empty, root(), off)
      assert(planned(refused, "decision-needs-owner").isActive)
      assert(messages(refused, ruleOverrideRefused).length == 1)
      val allowed = RulePlan.merge(Chunk.empty, root(rule("decision-needs-owner")), off)
      assert(!planned(allowed, "decision-needs-owner").isActive)
      assert(messages(allowed, ruleOverrideRefused) == Chunk.empty)
    }

    "built-in rule sets are overridable" in {
      val plan = RulePlan.merge(
        Chunk(RuleSets.advisory),
        PolicyLayer(),
        Chunk(RuleLayer.CommandLine(disabled = Chunk(rule("link-broken"))))
      )
      assert(!planned(plan, "link-broken").isActive)
      assert(planned(plan, "concept-missing-title").source == "okf-advisory")
      assert(planned(plan, "concept-missing-title").overridable)
    }

    "a rule can replace an inherited rule" in {
      val bundlePack = packSource(
        ".rules/decisions.yaml",
        "pack: design\nrules:\n  - name: design-decision-needs-owner\n    replaces: decision-needs-owner\n    select: { type: Decision }\n    require: { fields: [owner, reviewer] }\n"
      )
      val plan = RulePlan.merge(Chunk.empty, root(), Chunk(RuleLayer.ForBundle(design, Chunk(bundlePack))))
      val old  = planned(plan, "decision-needs-owner")
      assert(!old.isActive)
      assert(old.replacedBy == Present(rule("design-decision-needs-owner")))
      val added = planned(plan, "design-decision-needs-owner")
      assert(added.isActive)
      assert(added.replaces == Present(rule("decision-needs-owner")))
      assert(added.definedIn == LayerOrigin.BundleLayer(design))
      assert(added.source == ".rules/decisions.yaml")
    }

    "replacing a rule that no layer below defines is a pack finding" in {
      val bundlePack = packSource(
        ".rules/x.yaml",
        "pack: x\nrules:\n  - name: new-rule\n    replaces: no-such-rule\n    section: A\n"
      )
      val plan   = RulePlan.merge(Chunk.empty, root(), Chunk(RuleLayer.ForBundle(design, Chunk(bundlePack))))
      val issues = plan.findings.filter(_.rule == rulePackInvalid)
      assert(issues.length == 1)
      assert(issues(0).subject == FindingSubject.Pack(".rules/x.yaml"))
    }

    "a second definition of a rule name is refused" in {
      val again = packSource(
        ".rules/again.yaml",
        "pack: again\nrules:\n  - name: decision-needs-owner\n    section: A\n"
      )
      val plan = RulePlan.merge(Chunk.empty, root(), Chunk(RuleLayer.ForBundle(design, Chunk(again))))
      assert(planned(plan, "decision-needs-owner").source == "rules/house.yaml")
      assert(messages(plan, ruleOverrideRefused).length == 1)
    }

    "only the configuration changes the policy rules" in {
      val plan = RulePlan.merge(
        Chunk.empty,
        PolicyLayer(severities = Chunk(ruleOverrideRefused -> Severity.Error)),
        Chunk(
          RuleLayer.ForBundle(design, disabled = Chunk(ruleOverrideRefused)),
          RuleLayer.CommandLine(severities = Chunk(ruleDisabled -> Severity.Error))
        )
      )
      assert(
        messages(plan, ruleOverrideRefused) == Chunk(
          "the bundle design cannot turn off `rule-override-refused`; only the configuration can",
          "the command line cannot change `rule-disabled`; only the configuration can"
        )
      )
      // The configuration change reaches validation through the config.
      assert(plan.config.severities == Map(ruleOverrideRefused -> Severity.Error))
    }

    "the configuration can turn off any rule without a finding" in {
      val plan = RulePlan.merge(
        Chunk(RuleSets.advisory),
        PolicyLayer(disabled = Chunk(rule("link-broken"), rule("validation-config-unknown-rule"))),
        Chunk.empty
      )
      assert(!planned(plan, "link-broken").isActive)
      assert(plan.findings.length == 0)
      // A name outside the plan goes to the validation config.
      assert(plan.config.disabled == Set(rule("validation-config-unknown-rule")))
    }

    "validation runs the plan with its findings" in {
      val plan = RulePlan.merge(
        Chunk(RuleSets.advisory),
        root(),
        Chunk(RuleLayer.ForBundle(design, disabled = Chunk(rule("decision-needs-owner"))))
      )
      val report = Okf.validateAt(epoch, knowledge("decisions/0001.md" -> decision("")), plan)
      val rows   = report.findings
        .filter(finding => finding.rule.value.startsWith("decision") || finding.rule.value.startsWith("rule-"))
        .map(finding => s"${finding.severity.show} ${finding.rule.value}")
      // Findings about the config sort before findings about documents.
      assert(
        rows ==
          Chunk("error decision-needs-owner", "warn rule-override-refused", "warn decision-needs-context")
      )
      // A pack rule runs one time: the profile gives no rules of its own.
      assert(report.ofRule(rule("decision-needs-owner")).length == 1)
    }

    "a pack below the policy root cannot mark its own rule overridable" in {
      val own = packSource(
        ".rules/own.yaml",
        "pack: own\nrules:\n  - name: bundle-rule\n    overridable: true\n    section: A\n"
      )
      val plan = RulePlan.merge(
        Chunk.empty,
        PolicyLayer(),
        Chunk(
          RuleLayer.ForBundle(design, Chunk(own)),
          RuleLayer.CommandLine(disabled = Chunk(rule("bundle-rule")))
        )
      )
      assert(!planned(plan, "bundle-rule").overridable)
      assert(planned(plan, "bundle-rule").isActive)
      assert(messages(plan, ruleOverrideRefused).length == 1)
    }
  }

  "invalid_test.mbt" - {

    "a pack that does not parse reports rule-pack-invalid and runs no rule" in {
      val bad = PackLoad.read(
        packOrigin("rules/bad.yaml"),
        "pack: bad\nrules:\n  - name: Bad_Name\n    section: A\n"
      )
      val lineOfBad = bad match
        case PackLoad.Invalid(_, error) => Present(error.line)
        case PackLoad.Loaded(_)         => Absent
      assert(lineOfBad == Present(3))
      val good = PackLoad.read(
        packOrigin("rules/good.yaml"),
        oneRule("    select: { type: Decision }\n    section: Context\n")
      )
      assert(good.isInstanceOf[PackLoad.Loaded])
      val report = validate(knowledge("a.md" -> decision("")), Chunk.empty, bad.profile, good.profile)
      assert(
        report.findings.map(finding => (finding.severity, finding.rule.value, finding.subject, finding.line)) == Chunk(
          (Severity.Error, "rule-pack-invalid", FindingSubject.Pack("rules/bad.yaml"), Present(3)),
          (Severity.Warning, "r", FindingSubject.Document(DocKey(label("."), "/a.md")), Absent)
        )
      )
    }

    "test cases: missing and unexpected findings" in {
      val pack = parse(
        """pack: p
          |rules:
          |  - name: needs-owner
          |    select: { type: Decision }
          |    require: { fields: [owner] }
          |tests:
          |  - fixture: fixtures/a
          |    expect:
          |      - { rule: needs-owner, path: /a.md }
          |      - { rule: needs-owner, path: /c.md, line: 9 }
          |""".stripMargin
      )
      val report = validate(
        knowledge("a.md" -> decision(""), "b.md" -> decision(""), "ok.md" -> decision("owner: me\n")),
        Chunk(RuleSets.advisory),
        pack.profile
      )
      val outcome = pack.tests(0).compare(pack, report.findings)
      assert(!outcome.passed)
      assert(outcome.missing.map(_.path) == Chunk("/c.md"))
      // Advisory findings do not count: only the rules of the pack.
      assert(outcome.unexpected.map(_.path) == Chunk("/b.md"))
      assert(TestOutcome(Chunk.empty, Chunk.empty).passed)
    }
  }
