package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*
import morphir.knowledge.okf.PackFixtures.*

class RulePlanTests extends Test[Any]:

  private val design: BundleLabel = label("design")
  private val ops: BundleLabel    = label("ops")

  private val refused: RuleName  = rule("rule-override-refused")
  private val disabled: RuleName = rule("rule-disabled")
  private val invalid: RuleName  = rule("rule-pack-invalid")

  private def source(path: String, text: String): RuleSource =
    RuleSource.FromPack(PackLoad.read(packOrigin(path), text))

  /** A pack at `rules/<name>.yaml` with one rule. */
  private def one(pack: String, rule: String, body: String): RuleSource =
    source(s"rules/$pack.yaml", s"pack: $pack\nrules:\n  - name: $rule\n$body")

  private val needsOwner: RuleSource = one(
    "house",
    "decision-needs-owner",
    "    severity: error\n    select: { type: Decision }\n    require: { fields: [owner] }\n"
  )

  private val uniqueTitles: RuleSource =
    one("titles", "unique-titles", "    select: { type: Decision }\n    unique: title\n")

  private val house: PolicyLayer = PolicyLayer(sources = Chunk(needsOwner))

  private def forDesign(sources: RuleSource*): RuleLayer = RuleLayer.ForBundle(design, Chunk.from(sources))

  /** Two bundles that each hold a decision with the title `X` and without an owner. */
  private val twoBundles: Knowledge = knowledge(
    placed("design", "kb/design", "a.md" -> concept("type: Decision\ntitle: X\ndescription: A\nteam: x")),
    placed("ops", "kb/ops", "b.md"       -> concept("type: Decision\ntitle: X\ndescription: B\nteam: x"))
  )

  private def validate(plan: RulePlan, knowledge: Knowledge = twoBundles): Report =
    Okf.validateAt(Instant.Epoch, knowledge, plan)

  private def subjects(report: Report, name: String): List[(String, Severity)] =
    report.ofRule(rule(name)).map(finding =>
      (finding.subject.document.map(_.show).getOrElse("-"), finding.severity)
    ).toList

  private def messages(plan: RulePlan, name: RuleName): Chunk[String] =
    plan.findings.filter(_.rule == name).map(_.message)

  private def planned(plan: RulePlan, name: String, bundle: BundleLabel = design): PlannedRule =
    found(plan.forBundle(bundle).rule(rule(name)))

  "a plan" - {
    "gives the profiles of all its layers" in {
      def profile(text: String): RuleSource = RuleSource.FromProfile(new Profile:
        def name = text)
      val plan = RulePlan.merge(
        Chunk.empty,
        PolicyLayer(sources = Chunk(profile("a"))),
        Chunk(forDesign(profile("b"), source("rules/c.yaml", "pack: c\nrules: []\n")))
      )
      assert(plan.profiles.map(_.name) == Chunk("a", "b", "c"))
    }
  }

  "a layer below the policy root" - {
    "can raise a severity, in its own bundle only" in {
      val titles = PolicyLayer(sources = Chunk(uniqueTitles))
      val raised = RuleLayer.ForBundle(design, severities = Chunk(rule("unique-titles") -> Severity.Error))
      val plan   = RulePlan.merge(Chunk.empty, titles, Chunk(raised))
      assert(planned(plan, "unique-titles").severityLayer == Present(LayerOrigin.BundleLayer(design)))
      assert(planned(plan, "unique-titles", ops).severityLayer == Absent)
      assert(plan.findings.isEmpty)
      assert(subjects(validate(plan), "unique-titles") ==
        List(("design:/a.md", Severity.Error), ("ops:/b.md", Severity.Warning)))
    }
    "cannot lower a severity that the policy root does not mark as overridable" in {
      val lowered = RuleLayer.ForBundle(design, severities = Chunk(rule("decision-needs-owner") -> Severity.Warning))
      val plan    = RulePlan.merge(Chunk.empty, house, Chunk(lowered))
      assert(planned(plan, "decision-needs-owner").severity == Severity.Error)
      assert(plan.findings.map(finding => (finding.rule, finding.severity, finding.subject)) ==
        Chunk((refused, Severity.Warning, FindingSubject.Configuration)))
      assert(validate(plan).ofRule(refused) == plan.findings)
    }
    "can turn off a rule that the policy root marks as overridable" in {
      val ran    = RuleSet("own", Chunk(Rule(rule("duplicate-title"), Severity.Error, _ => throw Exception("it ran"))))
      val policy = PolicyLayer(overridable = Chunk(rule("duplicate-title")))
      val off    = RuleLayer.CommandLine(disabled = Chunk(rule("duplicate-title")))
      val plan   = RulePlan.merge(Chunk(ran), policy, Chunk(off))
      val expected = Finding(
        Severity.Info,
        disabled,
        FindingSubject.Configuration,
        Absent,
        "the command line turns off `duplicate-title`"
      )
      assert(planned(plan, "duplicate-title").disabledBy == Present(LayerOrigin.CommandLine))
      assert(plan.defaults.active.isEmpty)
      assert(validate(plan).findings == Chunk(expected))
    }
    "can turn off a rule for its own bundle only, and the rule still compares every bundle" in {
      val titles = PolicyLayer(sources = Chunk(uniqueTitles), overridable = Chunk(rule("unique-titles")))
      val plan   =
        RulePlan.merge(Chunk.empty, titles, Chunk(RuleLayer.ForBundle(design, disabled = Chunk(rule("unique-titles")))))
      assert(!planned(plan, "unique-titles").isActive)
      assert(planned(plan, "unique-titles", ops).isActive)
      assert(subjects(validate(plan), "unique-titles") == List(("ops:/b.md", Severity.Warning)))
    }
    "cannot define a rule again, and the first definition stays" in {
      val again = one("design", "decision-needs-owner", "    section: Context\n")
      val plan  = RulePlan.merge(Chunk.empty, house, Chunk(forDesign(again)))
      assert(planned(plan, "decision-needs-owner").source == "rules/house.yaml")
      assert(
        messages(plan, refused) == Chunk(
          "the bundle design defines the rule `decision-needs-owner` again in rules/design.yaml; " +
            "rules/house.yaml already defines it. Use `replaces` to replace a rule."
        )
      )
      assert(subjects(validate(plan), "decision-needs-owner").length == 2)
    }
    "that names an unknown rule gives a finding" in {
      val typo = rule("no-such-rule")
      val plan = RulePlan.merge(
        Chunk.empty,
        house,
        Chunk(RuleLayer.ForBundle(design, severities = Chunk(typo -> Severity.Error), disabled = Chunk(typo)))
      )
      assert(
        messages(plan, refused) == Chunk(
          "the bundle design changes `no-such-rule`, but no active rule has that name",
          "the bundle design turns off `no-such-rule`, but no active rule has that name"
        )
      )
    }
  }

  "a rule of a bundle layer" - {
    "compares only the documents of its bundle" in {
      val plan = RulePlan.merge(Chunk.empty, layers = Chunk(forDesign(uniqueTitles)))
      assert(validate(plan).findings.isEmpty)
      assert(planned(plan, "unique-titles").definedIn == LayerOrigin.BundleLayer(design))
      assert(plan.forBundle(ops).rules.isEmpty && plan.defaults.rules.isEmpty)
    }
    "compares every document when it is at the policy root" in {
      val found = validate(RulePlan.merge(Chunk.empty, PolicyLayer(sources = Chunk(uniqueTitles))))
      assert(subjects(found, "unique-titles").map(_._1) == List("design:/a.md", "ops:/b.md"))
      assert(found.findings(0).message.contains("ops:/b.md"))
    }
    "counts links to other bundles" in {
      val all = knowledge(
        placed(
          "design",
          "kb/design",
          "a.md" -> concept("type: Decision", "[i](../ops/i.md)"),
          "b.md" -> concept(
            "type: Decision"
          )
        ),
        placed("ops", "kb/ops", "i.md" -> concept("type: Intent"), "c.md" -> concept("type: Decision"))
      )
      val links = one("links", "needs-intent", "    select: { type: Decision }\n    links: { to: { type: Intent } }\n")
      val plan  = RulePlan.merge(Chunk.empty, layers = Chunk(forDesign(links)))
      assert(subjects(validate(plan, all), "needs-intent").map(_._1) == List("design:/b.md"))
    }
    "does not select from a bundle whose label only ends in the same way" in {
      val all = knowledge(
        placed("design", "kb/design", "a.md"      -> concept("type: Decision")),
        placed("old/design", "old/design", "b.md" -> concept("type: Decision"))
      )
      val plan = RulePlan.merge(Chunk.empty, layers = Chunk(forDesign(needsOwner)))
      assert(subjects(validate(plan, all), "decision-needs-owner").map(_._1) == List("design:/a.md"))
    }
    "can be in the layers of several bundles" in {
      val plan =
        RulePlan.merge(
          Chunk.empty,
          layers = Chunk(design, ops).map(RuleLayer.ForBundle(_, Chunk(uniqueTitles, needsOwner)))
        )
      assert(plan.findings.isEmpty)
      assert(validate(plan).findings.map(finding => (finding.rule.value, finding.subject.bundle)) ==
        Chunk(("decision-needs-owner", Present(design)), ("decision-needs-owner", Present(ops))))
    }
    "in code sees only the documents of its bundle, and reports only them" in {
      val sees = Rule(
        rule("sees"),
        Severity.Info,
        context =>
          context.knowledge.concepts.map((placed, concept) => Issue.at(placed.key(concept), "seen")) :+
            Issue.at(key("ops", "/b.md"), "not mine") :+ Issue(FindingSubject.Configuration, Absent, "about the run")
      )
      val profile = new Profile:
        def name              = "kb"
        override def ruleSets = Chunk(RuleSet("kb", Chunk(sees)))
      val found = validate(RulePlan.merge(Chunk.empty, layers = Chunk(forDesign(RuleSource.FromProfile(profile)))))
      assert(found.findings.map(_.message) == Chunk("about the run", "seen"))
    }
  }

  "the vocabulary of a bundle layer" - {

    val team = source("rules/team.yaml", "pack: team\nvocabulary:\n  - key: team\n")

    def unknown(plan: RulePlan) = subjects(validate(plan), "frontmatter-unknown-key").map(_._1)

    "is known in its bundle only" in {
      assert(unknown(RulePlan.merge(Chunk(RuleSets.advisory))) == List("design:/a.md", "ops:/b.md"))
      assert(unknown(RulePlan.merge(Chunk(RuleSets.advisory), layers = Chunk(forDesign(team)))) == List("ops:/b.md"))
      assert(unknown(RulePlan.merge(Chunk(RuleSets.advisory), PolicyLayer(sources = Chunk(team)))) == Nil)
    }
    "can differ from that of another bundle, and not from that of the policy root" in {
      def described(text: String) =
        source(s"rules/$text.yaml", s"pack: $text\nvocabulary:\n  - { key: team, description: $text }\n")
      val local     = Chunk(forDesign(described("a")), RuleLayer.ForBundle(ops, Chunk(described("b"))))
      val conflicts = (policy: PolicyLayer) =>
        validate(RulePlan.merge(Chunk.empty, policy, local)).ofRule(rule("profile-conflict")).map(_.subject)
      assert(conflicts(PolicyLayer()).isEmpty)
      assert(conflicts(PolicyLayer(sources = Chunk(described("a")))) == Chunk(FindingSubject.Pack("rules/b.yaml")))
    }
  }

  "a rule with `replaces`" - {

    val own = one(
      "design",
      "design-decision-needs-owner",
      "    replaces: decision-needs-owner\n    select: { type: Decision }\n    require: { fields: [owner, reviewer] }\n"
    )

    "runs in the place of the other rule, in its bundle only" in {
      val plan = RulePlan.merge(Chunk.empty, house, Chunk(forDesign(own)))
      assert(plan.findings.isEmpty)
      assert(plan.forBundle(design).active.map(_.name.value) == Chunk("design-decision-needs-owner"))
      assert(planned(plan, "decision-needs-owner").replacedBy == Present(rule("design-decision-needs-owner")))
      assert(
        validate(plan).findings.map(finding => (finding.rule.value, finding.subject.document.map(_.show))) == Chunk(
          ("decision-needs-owner", Present("ops:/b.md")),
          ("design-decision-needs-owner", Present("design:/a.md")),
          ("design-decision-needs-owner", Present("design:/a.md"))
        )
      )
    }
    "that no layer below defines gives rule-pack-invalid, and runs" in {
      val plan = RulePlan.merge(Chunk.empty, layers = Chunk(forDesign(own)))
      assert(plan.findings.map(finding => (finding.rule, finding.severity, finding.subject)) ==
        Chunk((invalid, Severity.Error, FindingSubject.Pack("rules/design.yaml"))))
      assert(plan.findings(0).message == "the rule `design-decision-needs-owner` replaces `decision-needs-owner`, " +
        "but no active rule in a layer below has that name")
      assert(subjects(validate(plan), "design-decision-needs-owner").length == 2)
    }
    "can be on the command line" in {
      val plan = RulePlan.merge(Chunk.empty, house, Chunk(RuleLayer.CommandLine(Chunk(own))))
      assert(plan.findings.isEmpty)
      assert(validate(plan).findings.map(_.rule.value).distinct == Chunk("design-decision-needs-owner"))
    }
  }

  "the command line" - {
    "can name a rule that only one bundle has" in {
      val raise = RuleLayer.CommandLine(severities = Chunk(rule("unique-titles") -> Severity.Error))
      val plan  = RulePlan.merge(Chunk.empty, layers = Chunk(raise, forDesign(uniqueTitles)))
      assert(plan.findings.isEmpty)
      assert(planned(plan, "unique-titles").severityLayer == Present(LayerOrigin.CommandLine))
    }
    "gives one finding for a change that it makes in every bundle" in {
      val off  = RuleLayer.CommandLine(disabled = Chunk(rule("link-broken"), rule("decision-needs-owner")))
      val plan = RulePlan.merge(Chunk(RuleSets.advisory), house, Chunk(forDesign(uniqueTitles), off))
      assert(plan.findings.map(_.rule) == Chunk(disabled, refused))
    }
  }

  "the policy root" - {
    "can change the rules that a layer below adds" in {
      val policy = PolicyLayer(
        severities = Chunk(rule("unique-titles") -> Severity.Info),
        disabled = Chunk(rule("decision-needs-owner"))
      )
      val plan = RulePlan.merge(Chunk.empty, policy, Chunk(forDesign(uniqueTitles, needsOwner)))
      assert(planned(plan, "unique-titles").severity == Severity.Info)
      assert(planned(plan, "decision-needs-owner").disabledBy == Present(LayerOrigin.PolicyRoot))
      assert(plan.config == ValidationConfig.empty)
      assert(plan.findings.isEmpty && validate(plan).findings.isEmpty)
    }
    "can change the rules of the merge and of the run" in {
      val policy = PolicyLayer(
        sources = Chunk(source("bad.yaml", "")),
        severities = Chunk(invalid -> Severity.Info),
        disabled = Chunk(refused)
      )
      val plan = RulePlan.merge(
        Chunk.empty,
        policy,
        Chunk(RuleLayer.CommandLine(disabled = Chunk(rule("no-such-rule"))))
      )
      assert(plan.findings.map(finding => (finding.rule, finding.severity)) == Chunk((invalid, Severity.Info)))
      assert(validate(plan).findings == plan.findings)
    }
    "that names an unknown rule gives validation-config-unknown-rule" in {
      val plan = RulePlan.merge(Chunk.empty, PolicyLayer(disabled = Chunk(rule("link-broke"))))
      assert(validate(plan).findings.map(_.rule.value) == Chunk("validation-config-unknown-rule"))
    }
    "gives its options to the rules" in {
      val option = Rule(
        rule("option"),
        Severity.Info,
        context => Chunk(Issue(FindingSubject.Configuration, Absent, s"${context.options.countIndexLinks}"))
      )
      val plan = RulePlan.merge(Chunk(RuleSet("x", Chunk(option))), PolicyLayer(options = OkfOptions(true)))
      assert(validate(plan).findings.map(_.message) == Chunk("true"))
    }
  }

  "an invalid pack" - {
    "gives rule-pack-invalid, and the other packs run" in {
      val bad  = source("rules/bad.yaml", "pack: bad\nrules:\n  - name: r\n")
      val plan = RulePlan.merge(Chunk.empty, PolicyLayer(sources = Chunk(bad, needsOwner)), Chunk(forDesign(bad)))
      assert(plan.findings.map(finding => (finding.rule, finding.subject, finding.line)) ==
        Chunk((invalid, FindingSubject.Pack("rules/bad.yaml"), Present(3))))
      assert(validate(plan).ofRule(invalid) == plan.findings)
      assert(subjects(validate(plan), "decision-needs-owner").length == 2)
    }
  }

  "a profile in a plan" - {

    final class Counting extends Profile:
      val calls: scala.collection.mutable.Map[String, Int] = scala.collection.mutable.Map.empty
      private def count[A](hook: String)(value: A): A      =
        calls.update(hook, calls.getOrElse(hook, 0) + 1)
        value
      def name                                           = "kb"
      override def vocabulary: Chunk[KeyDefinition]      = count("vocabulary")(Chunk(KeyDefinition("team")))
      override def severities: Chunk[(String, Severity)] =
        count("severities")(Chunk("own" -> Severity.Error, "duplicate-title" -> Severity.Error))
      override def relations(bundle: Placed, document: Concept): Chunk[Link] = Chunk(Link("", "/b.md"))
      override def ruleSets: Chunk[RuleSet]                                  = count("ruleSets") {
        val edges: ValidationContext => Chunk[Issue] = context =>
          context.graph.edges.filter(_.kind == EdgeKind.Relation("kb")).map(edge => Issue.at(edge.from, "linked"))
        Chunk(RuleSet("kb", Chunk(Rule(rule("own"), Severity.Info, edges))))
      }

    "gives rules, vocabulary, links and the severities of its own rules" in {
      val profile = Counting()
      val policy  = PolicyLayer(sources = Chunk(RuleSource.FromProfile(profile)))
      val plan    = RulePlan.merge(Chunk(RuleSets.advisory), policy)
      val found   = validate(plan)
      assert(subjects(found, "own").map(_._2) == List(Severity.Error, Severity.Error))
      assert(subjects(found, "frontmatter-unknown-key") == Nil)
      assert(planned(plan, "own").source == "kb")
      assert(planned(plan, "duplicate-title").severity == Severity.Warning)
      assert(profile.calls.toMap == Map("vocabulary" -> 1, "severities" -> 1, "ruleSets" -> 1))
    }
    "that fails is a profile-invalid error, and the others run" in {
      val failing = new Profile:
        def name              = "bad"
        override def ruleSets = throw IllegalStateException("no luck")
      val found = validate(RulePlan.merge(
        Chunk.empty,
        PolicyLayer(sources = Chunk(RuleSource.FromProfile(failing), needsOwner))
      ))
      assert(found.ofRule(rule("profile-invalid")).map(_.subject) == Chunk(FindingSubject.Profile("bad")))
      assert(subjects(found, "decision-needs-owner").length == 2)
    }
    "that is a pack is merged as a pack" in {
      val wrapped = RuleSource.FromProfile(pack(oneRule("    overridable: true\n    section: A\n")).profile)
      val plan    = RulePlan.merge(Chunk.empty, PolicyLayer(sources = Chunk(wrapped)))
      assert(planned(plan, "r").overridable)
      assert(planned(plan, "r").source == origin.value)
    }
    "whose check fails gives rule-failed with the profile as subject" in {
      val failing = new Profile:
        def name              = "kb"
        override def ruleSets =
          Chunk(RuleSet("kb", Chunk(Rule(rule("thrower"), Severity.Info, _ => throw IllegalStateException("no luck")))))
      val found = validate(RulePlan.merge(Chunk.empty, layers = Chunk(forDesign(RuleSource.FromProfile(failing)))))
      assert(found.findings.map(finding => (finding.rule.value, finding.subject)) ==
        Chunk(("rule-failed", FindingSubject.Profile("kb"))))
    }
  }

  "a plan" - {

    val layers = Chunk(
      RuleLayer.ForBundle(
        design,
        Chunk(uniqueTitles),
        severities = Chunk(rule("decision-needs-owner") -> Severity.Info),
        disabled = Chunk(rule("link-broken"))
      ),
      RuleLayer.ForBundle(ops, disabled = Chunk(rule("no-such-rule"))),
      RuleLayer.CommandLine(severities = Chunk(rule("concept-missing-title") -> Severity.Error))
    )

    "is the same for the same layers" in {
      def seen(plan: RulePlan) =
        (plan.defaults, plan.forBundle(design), plan.forBundle(ops), plan.findings, validate(plan))
      val first = RulePlan.merge(Chunk(RuleSets.advisory), house, layers)
      assert(seen(first) == seen(RulePlan.merge(Chunk(RuleSets.advisory), house, layers)))
      assert(first.findings.map(_.rule) == Chunk(refused, disabled, refused))
    }
    "applies the command line last, whatever the order of the caller" in {
      val moved = RulePlan.merge(Chunk(RuleSets.advisory), house, layers.drop(2) ++ layers.take(2))
      assert(moved.forBundle(design) == RulePlan.merge(Chunk(RuleSets.advisory), house, layers).forBundle(design))
    }
    "lists the rules in the order of the layers" in {
      val rules = RulePlan.merge(Chunk(RuleSets.okfV03Conformance), house, layers).forBundle(design).rules
      assert(rules.map(_.name) == RuleSets.okfV03Conformance.rules.map(_.name) ++
        Chunk(rule("decision-needs-owner"), rule("unique-titles")))
    }
    "reads the time from the clock effect" in {
      val clock = Rule(
        rule("now"),
        Severity.Info,
        context => Chunk(Issue(FindingSubject.Configuration, Absent, context.now.toString))
      )
      val september = instant("2026-09-01T00:00:00Z")
      Clock.withTimeControl { control =>
        control.set(september).andThen {
          Okf.validate(twoBundles, RulePlan.merge(Chunk(RuleSet("clock", Chunk(clock))))).map(report =>
            assert(report.findings.map(_.message) == Chunk(september.toString))
          )
        }
      }
    }
  }
