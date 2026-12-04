package morphir.knowledge.hosting

import kyo.*
import kyo.test.*
import morphir.knowledge.hosting.Fixtures.*
import morphir.knowledge.okf.*

/** The scenarios of the knowledge-base-conformance specification about the rules of the registers. */
class RecordProfileTests extends Test[Any]:

  private val both = Set(RecordType.Decision, RecordType.Intent)

  private def decision(keys: String*): String =
    concept(("type: Decision Record" +: "decided: 2026-07-28" +: keys).mkString("\n"))

  private val accepted: String = decision("state: Accepted")

  private def intent(keys: String*): String =
    concept(("type: Intent" +: "created: 2026-07-28" +: "state_since: 2026-11-28" +: keys).mkString("\n"))

  private val backlog: String = intent("kind: feature", "state: Backlog")

  private def index(keys: String*): String = s"---\nokf_version: \"0.3\"\n${keys.map(_ + "\n").mkString}---\n\n# X\n"

  private val intentIndex: String = index("intent: true", "system: pkg:maven/a/b", "capability_bundle: acme")

  /** The findings of the rules of the registers in a store with a bundle `acme` and an intent bundle `work`. */
  private def check(
      checks: Set[RecordType],
      mirrors: MirrorPolicy = MirrorPolicy.none
  )(files: (String, String)*): CheckResult < (Abort[HostingException] & Async) =
    val all  = Map("acme/index.md" -> index(), "work/index.md" -> intentIndex) ++ files
    val only = RulePlan.merge(Chunk.empty, PolicyLayer(Chunk(RuleSource.FromProfile(RecordProfile(checks, mirrors)))))
    Fixtures.check(
      memory(all.map((path, text) => (s"kb/bundles/$path", text))),
      CheckPlan(only, mirrors, Present(december))
    )

  private def findings(checks: Set[RecordType])(files: (
      String,
      String
  )*): List[String] < (Abort[HostingException] & Async) =
    check(checks)(files*).map(found(_, "").map(_.stripPrefix("kb/bundles/")))

  private def decisions(files: (String, String)*): List[String] < (Abort[HostingException] & Async) =
    findings(Set(RecordType.Decision))(files*)

  private def intents(files: (String, String)*): List[String] < (Abort[HostingException] & Async) =
    findings(Set(RecordType.Intent))(files*)

  private def messages(result: CheckResult, name: String): List[String] =
    result.report.ofRule(rule(name)).map(_.message).toList

  "the profile" - {
    "has rules for the chosen registers only" in
      Kyo.foreach(Chunk(Set.empty[RecordType], Set(RecordType.Decision), Set(RecordType.Intent), both))(checks =>
        findings(checks)(
          "acme/0001-a.md" -> decision("state: x"),
          "work/0001-b.md" -> intent("kind: feature", "state: x")
        )
      ).map(found =>
        assert(
          found == Chunk(
            Nil,
            List("acme/0001-a.md decision-state-unknown"),
            List("work/0001-b.md intent-state-missing"),
            List("acme/0001-a.md decision-state-unknown", "work/0001-b.md intent-state-missing")
          )
        )
      )
    "knows the keys of both registers in every case" in {
      val files = Map(
        "kb/bundles/acme/index.md"     -> index("record_prefixes: {UI: Screens}"),
        "kb/bundles/acme/0001-a.md"    -> accepted,
        "kb/bundles/acme/0002-b.md"    -> backlog,
        "kb/bundles/acme/UI-0001-c.md" -> decision("state: Accepted", "former_ids: [\"0003\"]")
      )
      Fixtures.check(memory(files), plan(RecordProfile(Set.empty))).map(result =>
        assert(found(result, "frontmatter-unknown-key").isEmpty)
      )
    }
    "has no conflict in a plan, and reports an id in either register" in
      check(both)(
        "acme/0001-a.md" -> decision("state: Superseded", "superseded_by: 0002"),
        "acme/0002-b.md" -> decision("state: Accepted", "supersedes: [0001]"),
        "work/0001-a.md" -> intent("kind: docs", "state: Superseded", "superseded_by: 0002"),
        "work/0002-b.md" -> backlog
      ).map { result =>
        assert(
          found(result, "") ==
            List("kb/bundles/acme/0001-a.md superseded-by-id", "kb/bundles/work/0001-a.md superseded-by-id")
        )
        assert(messages(result, "superseded-by-id").forall(_.contains("write `superseded_by: /0002-b.md`")))
      }
    "gives each rule with its severity" in {
      val severities = RecordProfile(both).ruleSets.flatMap(_.rules).map(rule => (rule.name.value, rule.severity))
      val warnings   = severities.collect { case (name, Severity.Warning) => name }.toSet
      assert(severities.map((name, _) => name).distinct.length == severities.length)
      assert(
        warnings == Set(
          "superseded-by-id",
          "decision-decided-missing",
          "decision-supersede-not-mutual",
          "intent-no-system",
          "intent-no-capability-bundle",
          "intent-duplicate-id",
          "intent-released-no-capability-internal",
          "intent-stale",
          "intent-artifact-not-purl"
        )
      )
      assert(severities.forall((_, severity) => severity != Severity.Info))
    }
  }

  "a decision" - {
    "is accepted when it has everything" in
      decisions(
        "acme/0001-a.md" -> decision("state: Superseded", "status: deprecated", "superseded_by: /0002-b.md"),
        "acme/0002-b.md" -> decision("state: accepted", "supersedes: [\"0001\"]"),
        "acme/0003-c.md" -> decision("state: Withdrawn", "reason: Nobody needs it.")
      ).map(found => assert(found.isEmpty))
    "needs an id, a known state and a date" in
      decisions(
        "acme/a.md"      -> accepted,
        "acme/0002-b.md" -> decision(),
        "acme/0003-c.md" -> concept("type: Decision Record\nstate: Accepted"),
        "acme/0004-d.md" -> concept("type: Decision Record\nstate: Accepted\ndecided: 2026-02-30")
      ).map(found =>
        assert(
          found == List(
            "acme/0002-b.md decision-state-unknown",
            "acme/0003-c.md decision-decided-missing",
            "acme/0004-d.md decision-decided-missing",
            "acme/a.md decision-no-id"
          )
        )
      )
    "needs its own id in its bundle" in
      decisions("acme/0001-a.md" -> accepted, "acme/0001-b.md" -> accepted, "work/0001-c.md" -> accepted).map(found =>
        assert(found == List("acme/0001-a.md decision-duplicate-id", "acme/0001-b.md decision-duplicate-id"))
      )
    "that is withdrawn needs a reason" in
      decisions("acme/0001-a.md" -> decision("state: Withdrawn")).map(found =>
        assert(found == List("acme/0001-a.md decision-withdrawn-no-reason"))
      )
    "that is superseded needs a successor that is a decision of the bundle" in
      decisions(
        "acme/0001-a.md" -> decision("state: Superseded"),
        "acme/0002-b.md" -> decision("state: Superseded", "superseded_by: /gone.md"),
        "acme/0003-c.md" -> decision("state: Superseded", "superseded_by: /note.md"),
        "acme/0004-d.md" -> decision("state: Superseded", "superseded_by: 0009"),
        "acme/note.md"   -> note("Note")
      ).map(found =>
        assert(
          found == List(
            "acme/0001-a.md decision-superseded-no-successor",
            "acme/0002-b.md decision-superseded-unknown",
            "acme/0003-c.md decision-superseded-unknown",
            "acme/0004-d.md decision-superseded-unknown"
          )
        )
      )
    "names its successor and is named by it, in any state" in
      decisions(
        "acme/0001-a.md" -> decision("state: Accepted", "status: deprecated", "superseded_by: /0002-b.md"),
        "acme/0002-b.md" -> accepted,
        "acme/0003-c.md" -> accepted,
        "acme/0004-d.md" -> decision("state: Accepted", "supersedes: [3]")
      ).map(found =>
        assert(
          found == List("acme/0001-a.md decision-supersede-not-mutual", "acme/0004-d.md decision-supersede-not-mutual")
        )
      )
    "names the complete file name when it has words" in
      decisions(
        "acme/0001-use-csv.md" -> accepted,
        "acme/0002-b.md"       -> decision("state: Accepted", "supersedes: [0001-use-json, \"0009\"]")
      ).map(found =>
        assert(
          found == List("acme/0002-b.md decision-supersedes-unknown", "acme/0002-b.md decision-supersedes-unknown")
        )
      )
  }

  "an id prefix" - {
    val screens = "acme/index.md" -> index("record_prefixes: {UI: Screens and components}")

    "is accepted when the index of the bundle registers it, and is not necessary" in
      decisions(screens, "acme/UI-0001-host.md" -> accepted, "acme/0001-a.md" -> accepted).map(found =>
        assert(found.isEmpty)
      )
    "is reported with the registered ones when it is another one" in
      check(Set(RecordType.Decision))(screens, "acme/GUI-0001-host.md" -> accepted).map(result =>
        assert(
          messages(result, "decision-prefix-unregistered") == List(
            "the id prefix `GUI` is not registered in `record_prefixes` of acme:/index.md; it registers `UI`"
          )
        )
      )
    "is reported for an intent too, where another bundle does not count" in
      intents(screens, "work/UI-0001-host.md" -> backlog).map(found =>
        assert(found == List("work/UI-0001-host.md intent-prefix-unregistered"))
      )
    "must be valid in the index, and is reported one time for both registers" in
      check(both)("acme/index.md" -> index("record_prefixes: {ui: Screens, KB: }")).map { result =>
        assert(shown(result) == List.fill(2)("kb/bundles/acme/index.md:3 error record-prefix-invalid"))
        assert(messages(result, "record-prefix-invalid").exists(_.contains("`ui`")))
      }
  }

  "an intent" - {
    "is accepted when it has everything" in
      intents(
        "acme/cap.md"    -> note("Cap"),
        "work/0001-a.md" -> intent("kind: Feature", "state: Released", "capability: acme:/cap.md"),
        "work/0002-b.md" -> intent("kind: docs", "state: in-progress", "artifacts: [\"pkg:maven/a/b@1\"]"),
        "work/0003-c.md" -> intent("kind: bug", "state: Cancelled", "reason: It is correct."),
        "work/0004-d.md" -> intent("kind: bug", "state: Superseded", "superseded_by: /0002-b.md")
      ).map(found => assert(found.isEmpty))
    "is only in a bundle that says so" in
      intents("acme/0001-a.md" -> intent()).map(found => assert(found.isEmpty))
    "is checked in every bundle that says so" in
      intents("acme/index.md" -> index("intent: \"True\""), "acme/0001-a.md" -> intent("state: Backlog")).map(found =>
        assert(
          found == List(
            "acme/0001-a.md intent-kind-missing",
            "acme/index.md intent-no-capability-bundle",
            "acme/index.md intent-no-system"
          )
        )
      )
    "needs a state, a kind and two dates" in
      intents("work/0001-a.md" -> concept("type: Intent\nkind: x")).map(found =>
        assert(
          found == List(
            "work/0001-a.md intent-created-missing",
            "work/0001-a.md intent-kind-missing",
            "work/0001-a.md intent-state-missing",
            "work/0001-a.md intent-state-since-missing"
          )
        )
      )
    "warns when it shares its id" in
      check(Set(RecordType.Intent))("work/0035-a.md" -> backlog, "work/0035-b.md" -> backlog).map(result =>
        assert(
          shown(result) == List(
            "kb/bundles/work/0035-a.md:1 warn intent-duplicate-id",
            "kb/bundles/work/0035-b.md:1 warn intent-duplicate-id"
          )
        )
      )
    "that is released names what it produced" in
      intents(
        "work/0001-a.md" -> intent("kind: feature", "state: Released"),
        "work/0002-b.md" -> intent("kind: build", "state: Released"),
        "work/0003-c.md" -> intent("kind: feature", "state: Released", "capability: /cap.md"),
        "work/0004-d.md" -> intent("kind: feature", "state: Released", "capability: acme:/gone.md"),
        "work/0005-e.md" -> intent("kind: feature", "state: Released", "capability: gone:/cap.md")
      ).map(found =>
        assert(
          found == List(
            "work/0001-a.md intent-released-no-capability",
            "work/0002-b.md intent-released-no-capability-internal",
            "work/0003-c.md intent-capability-malformed",
            "work/0004-d.md intent-capability-unresolved",
            "work/0005-e.md intent-capability-unresolved"
          )
        )
      )
    "can name the last part of a grouped bundle" in
      intents(
        "group/lib/index.md" -> index(),
        "group/lib/cap.md"   -> note("Cap"),
        "work/0001-a.md"     -> intent("kind: feature", "state: Released", "capability: lib:/cap.md"),
        "work/0002-b.md"     -> intent("kind: feature", "state: Released", "capability: group/lib:/cap.md")
      ).map(found => assert(found.isEmpty))
    "names the bundle with the complete label before one with that last part" in
      intents(
        "group/lib/index.md" -> index(),
        "group/lib/one.md"   -> note("One"),
        "lib/index.md"       -> index(),
        "lib/two.md"         -> note("Two"),
        "work/0001-a.md"     -> intent("kind: feature", "state: Released", "capability: lib:/one.md"),
        "work/0002-b.md"     -> intent("kind: feature", "state: Released", "capability: lib:/two.md")
      ).map(found => assert(found == List("work/0001-a.md intent-capability-unresolved")))
    "that is cancelled or superseded says why, or by what" in
      intents(
        "work/0001-a.md" -> intent("kind: bug", "state: Cancelled"),
        "work/0002-b.md" -> intent("kind: bug", "state: Superseded"),
        "work/0003-c.md" -> intent("kind: bug", "state: Superseded", "superseded_by: /gone.md")
      ).map(found =>
        assert(
          found == List(
            "work/0001-a.md intent-cancelled-no-reason",
            "work/0002-b.md intent-superseded-no-successor",
            "work/0003-c.md intent-superseded-unknown"
          )
        )
      )
    "is stale after the limit of its bundle, when somebody works on it" in {
      def since(state: String) =
        concept(s"type: Intent\ncreated: 2026-07-28\nstate_since: 2026-10-03\nkind: bug\nstate: $state")
      val files = Seq("work/0001-a.md" -> since("InProgress"), "work/0002-b.md" -> since("Backlog"))
      for
        atLimit <- intents(files*)
        shorter <- check(Set(RecordType.Intent))(
          (files :+ ("work/index.md" -> intentIndex.replace("intent: true", "intent: true\nstale_after_days: 59")))*
        )
      yield
        assert(atLimit.isEmpty)
        assert(messages(shorter, "intent-stale") ==
          List("the intent is in InProgress for 60 days, and the limit is 59"))
    }
    "names its artifacts as Package URLs" in
      intents("work/0001-a.md" -> intent("kind: bug", "state: Backlog", "artifacts: [morphir-core]")).map(found =>
        assert(found == List("work/0001-a.md intent-artifact-not-purl"))
      )
  }

  "a mirrored record" - {
    "has no part in the ids and the successors of the authored ones" in {
      val rules   = RecordProfile(both).ruleSets.flatMap(_.rules).map(_.name).toSet
      val mirrors = MirrorPolicy(Chunk(store("kb/bundles/acme/sources")), rules)
      check(both, mirrors)(
        "acme/sources/0001-theirs.md" -> concept("type: Decision Record"),
        "acme/0001-ours.md"           -> decision("state: Accepted", "supersedes: [2]"),
        "acme/0002-old.md"            -> decision("state: Superseded", "superseded_by: 0001")
      ).map { result =>
        assert(found(result, "") == List("kb/bundles/acme/0002-old.md superseded-by-id"))
        assert(messages(result, "superseded-by-id").forall(message => !message.contains("theirs")))
      }
    }
  }
