package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

class ProfileTests extends Test[Any]:

  private val now = instant("2026-12-01T00:00:00Z")

  private def in(path: String): DocKey = key("acme", path)

  private def boom(message: String): Nothing = throw IllegalStateException(message)

  /** A rule that reports the concepts with a key that the vocabulary does not have. */
  private val unknownKeys: RuleSet = RuleSet(
    "keys",
    Chunk(
      Rule(
        rule("unknown-key"),
        Severity.Info,
        context =>
          context.knowledge.concepts.flatMap((placed, concept) =>
            Chunk.from(concept.frontmatter.extensions.keys)
              .filterNot(context.vocabulary.knows(placed.label, _))
              .map(key => Issue.at(placed.key(concept), key))
          )
      )
    )
  )

  private val example: Knowledge = acme("a.md" -> concept("type: T\nowner: data"))

  private def validate(
      profiles: Chunk[Profile],
      ruleSets: Chunk[RuleSet] = Chunk(unknownKeys),
      knowledge: Knowledge = example,
      config: ValidationConfig = ValidationConfig.empty
  ): Report =
    Okf.validateAt(now, knowledge, ruleSets, config, profiles)

  private def shown(report: Report): List[(String, FindingSubject, String)] =
    report.findings.map(finding => (finding.rule.value, finding.subject, finding.message)).toList

  private final class Keys(val name: String, keys: KeyDefinition*) extends Profile:
    override def vocabulary: Chunk[KeyDefinition] = Chunk.from(keys)

  private final class Named(val name: String) extends Profile

  "a profile" - {
    "that gives only a name changes nothing" in
      assert(validate(Chunk(Named("empty"))) == validate(Chunk.empty))
    "gives keys to the vocabulary" in {
      assert(shown(validate(Chunk.empty)) == List(("unknown-key", FindingSubject.Document(in("/a.md")), "owner")))
      assert(validate(Chunk(Keys("a", KeyDefinition("owner")))).findings.isEmpty)
    }
    "gives bundle keys to the vocabulary" in {
      val seen = Rule(
        rule("seen"),
        Severity.Info,
        context => Chunk(Issue.at(in("/a.md"), s"${Chunk("intent", "owner").map(context.vocabulary.knowsBundleKey)}"))
      )
      val intent = new Profile:
        def name                                      = "intent"
        override def bundleKeys: Chunk[KeyDefinition] = Chunk(KeyDefinition("intent"))
      assert(
        validate(Chunk(intent), Chunk(RuleSet("seen", Chunk(seen)))).findings.map(_.message) ==
          Chunk(s"${Chunk(true, false)}")
      )
    }
    "adds rules and relations, in the order of the caller" in {
      val linked = Rule(
        rule("linked"),
        Severity.Info,
        context => context.graph.edges.map(edge => Issue.at(edge.from, s"${edge.kind}"))
      )
      final class Linking(val name: String, sets: RuleSet*) extends Profile:
        override def ruleSets: Chunk[RuleSet]                                  = Chunk.from(sets)
        override def relations(bundle: Placed, document: Concept): Chunk[Link] = Chunk(Link("", "/a.md"))
      assert(
        validate(
          Chunk(Linking("b", RuleSet("own", Chunk(linked))), Linking("a")),
          Chunk.empty
        ).findings.map(_.message) ==
          Chunk("Relation(a)", "Relation(b)")
      )
    }
  }

  "profile severities" - {
    final class Severe(val name: String, override val severities: Chunk[(String, Severity)]) extends Profile

    def severity(profiles: Chunk[Profile], config: ValidationConfig = ValidationConfig.empty): Chunk[Severity] =
      validate(profiles, config = config).findings.map(_.severity)

    val first  = Severe("a", Chunk("unknown-key" -> Severity.Warning))
    val second = Severe("b", Chunk("unknown-key" -> Severity.Error))

    "replace the severity of the rule, and the first profile wins" in {
      assert(severity(Chunk(second)) == Chunk(Severity.Error))
      assert(severity(Chunk(first, second)) == Chunk(Severity.Warning))
    }
    "lose against the configuration" in
      assert(
        severity(Chunk(second), ValidationConfig(Map(rule("unknown-key") -> Severity.Info))) == Chunk(Severity.Info)
      )
    "with a name that is not kebab case make the profile invalid, and none of them applies" in {
      val invalid = Severe("bad", Chunk("unknown-key" -> Severity.Error, "Not Kebab" -> Severity.Error))
      assert(
        shown(validate(Chunk(invalid))) == List(
          (
            "profile-invalid",
            FindingSubject.Profile("bad"),
            "`severities` of the profile `bad` is not valid: `Not Kebab` is not a rule name in kebab case"
          ),
          ("unknown-key", FindingSubject.Document(in("/a.md")), "owner")
        )
      )
      assert(validate(Chunk(invalid)).findings.map(_.severity) == Chunk(Severity.Error, Severity.Info))
    }
  }

  "a failing part" - {
    "of a rule is a rule-failed error, and the other rules run" in {
      val thrower = RuleSet("x", Chunk(Rule(rule("thrower"), Severity.Info, _ => boom("no luck"))))
      val report  = validate(Chunk.empty, Chunk(thrower, unknownKeys))
      assert(
        shown(report) == List(
          ("rule-failed", FindingSubject.Configuration, "the rule `thrower` failed: no luck"),
          ("unknown-key", FindingSubject.Document(in("/a.md")), "owner")
        )
      )
      assert(report.findings(0).severity == Severity.Error)
    }
    "of a rule of a profile has the profile as subject" in {
      val profile = new Profile:
        def name              = "kb"
        override def ruleSets = Chunk(RuleSet("x", Chunk(Rule(rule("thrower"), Severity.Info, _ => boom("no luck")))))
      assert(validate(Chunk(profile), Chunk.empty).findings.map(_.subject) == Chunk(FindingSubject.Profile("kb")))
    }
    "of each hook is one profile-invalid error, and the other profiles count" in {
      val failing = new Profile:
        def name                                                  = "bad"
        override def vocabulary                                   = boom("1")
        override def bundleKeys                                   = boom("2")
        override def ruleSets                                     = boom("3")
        override def severities                                   = boom("4")
        override def relations(bundle: Placed, document: Concept) = boom("5")
      val report = validate(Chunk(failing, Keys("good", KeyDefinition("owner"))))
      assert(report.findings.forall(_.severity == Severity.Error))
      assert(
        shown(report) == List(
          "bundleKeys" -> "2",
          "relations"  -> "for `acme:/a.md`: 5",
          "ruleSets"   -> "3",
          "severities" -> "4",
          "vocabulary" -> "1"
        ).map((member, message) =>
          (
            "profile-invalid",
            FindingSubject.Profile("bad"),
            s"`$member` of the profile `bad` is not valid: $message"
          )
        )
      )
    }
    "is also a key that cannot be a frontmatter key" in {
      val report = validate(Chunk(Keys("bad", KeyDefinition("owner"), KeyDefinition("not a key"))))
      assert(report.findings.map(_.rule.value) == Chunk("profile-invalid", "unknown-key"))
      assert(report.findings(0).message.contains("`not a key`"))
    }
    "is also the name" in {
      val nameless = new Profile:
        def name: String = boom("no name")
      val report = validate(Chunk(nameless), Chunk.empty)
      assert(report.findings.map(_.rule.value) == Chunk("profile-invalid"))
      assert(report.findings(0).message.contains("`name`"))
    }
    "is configurable like any other finding" in {
      val bad = Chunk(Keys("bad", KeyDefinition("not a key")))
      val off = ValidationConfig(disabled = Set(rule("profile-invalid"), rule("rule-failed"), rule("profile-conflict")))
      assert(validate(bad, Chunk.empty, config = off).findings.isEmpty)
      val lowered = ValidationConfig(Map(rule("profile-invalid") -> Severity.Info))
      assert(validate(bad, Chunk.empty, config = lowered).findings.map(_.severity) == Chunk(Severity.Info))
    }
  }

  "two profiles" - {
    "that define a key differently conflict" in {
      val report = validate(
        Chunk(Keys("a", KeyDefinition("owner", description = "A team")), Keys("b", KeyDefinition("owner")))
      )
      assert(
        shown(report) == List(
          (
            "profile-conflict",
            FindingSubject.Profile("b"),
            "the profiles `a` and `b` define the key `owner` differently"
          )
        )
      )
      assert(report.findings(0).severity == Severity.Error)
    }
    "that define a key with other values conflict" in
      assert(
        validate(Chunk(Keys("a", KeyDefinition("owner", Chunk("x"))), Keys("b", KeyDefinition("owner", Chunk("y")))))
          .findings.map(_.rule.value) == Chunk("profile-conflict")
      )
    "that define a key in the same way do not conflict" in
      assert(validate(Chunk(Keys("a", KeyDefinition("owner")), Keys("b", KeyDefinition("owner")))).findings.isEmpty)
    "that define a bundle key differently conflict" in {
      final class BundleKeys(val name: String, description: String) extends Profile:
        override def bundleKeys: Chunk[KeyDefinition] = Chunk(KeyDefinition("intent", description = description))
      assert(
        validate(Chunk(BundleKeys("a", "x"), BundleKeys("b", "y")), Chunk.empty).findings.map(_.message) ==
          Chunk("the profiles `a` and `b` define the bundle key `intent` differently")
      )
    }
  }

  "Bundle.load" - {

    final class Assets(val name: String, isAsset: PartialFunction[String, Boolean]) extends Profile:
      override def treatsAsAsset(path: String): Boolean = isAsset.applyOrElse(path, (_: String) => false)

    val files = Map(
      "diagrams/a.md" -> concept("type: Diagram"),
      "diagrams/b.md" -> "---\n- not a mapping\n---\n",
      "orders.md"     -> concept("type: Table"),
      ".hidden/x.md"  -> concept("type: Table"),
      "query.sql"     -> "select 1"
    )

    "without profiles gives what Bundle.parse gives" in {
      assert(get(Bundle.load("acme", files, Seq("a.png"), Chunk.empty)) ==
        get(Bundle.parse("acme", files, Seq("a.png"))))
      assert(get(Bundle.parse("acme", files)).profileFailures.isEmpty)
    }
    "makes an asset of a Markdown file that one profile claims" in {
      val claiming = Assets("assets", { case path => path.startsWith("diagrams/") || path.startsWith(".") })
      val bundle   = get(Bundle.load("acme", files, Seq("diagrams/c.md", "notes.md"), Chunk(Named("x"), claiming)))
      assert(bundle.assets == Chunk("diagrams/a.md", "diagrams/b.md", "diagrams/c.md", "query.sql"))
      assert(bundle.documents.map(_.path) == Chunk("orders.md"))
      assert(bundle.invalid.isEmpty)
      val graph = Graph.build(
        knowledge(
          Placed(label("acme"), store("kb/acme"), bundle),
          placed("shared", "kb/shared", "x.md" -> concept("type: T", "[a](../acme/diagrams/a.md)"))
        )
      )
      assert(graph.edges.map(_.target) == Chunk(Target.Asset(store("kb/acme/diagrams/a.md"))))
    }
    "keeps a failure of the classifier, and validation reports it" in {
      val failing = Assets("failing", { case "diagrams/a.md" | "orders.md" => boom("no idea") })
      val working = Assets("working", { case "diagrams/b.md" => true })
      val bundle  = get(Bundle.load("acme", files, Nil, Chunk(failing, working)))
      assert(bundle.assets == Chunk("diagrams/b.md", "query.sql"))
      assert(bundle.concepts.map(_.path) == Chunk("diagrams/a.md", "orders.md"))
      assert(
        bundle.profileFailures ==
          Chunk(ProfileFailure("failing", ProfileHook.TreatsAsAsset, "for `diagrams/a.md`: no idea"))
      )
      val two = knowledge(
        Placed(label("acme"), store("kb/acme"), bundle),
        Placed(label("copy"), store("kb/copy"), bundle)
      )
      assert(
        shown(validate(Chunk(failing, working), Chunk.empty, two)) == List(
          (
            "profile-invalid",
            FindingSubject.Profile("failing"),
            "`treatsAsAsset` of the profile `failing` is not valid: for `diagrams/a.md`: no idea"
          )
        )
      )
    }
  }
