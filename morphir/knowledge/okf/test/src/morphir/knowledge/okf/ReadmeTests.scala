package morphir.knowledge.okf

import kyo.*
import kyo.test.*

/** The examples of the module README. Change both together. */
class ReadmeTests extends Test[Any]:

  val tables = Map(
    "index.md"  -> "# Tables\n\n* [Orders](orders.md) - The orders.\n",
    "orders.md" -> "---\ntype: Table\ntitle: Orders\n---\n\nSee the [glossary](../shared/glossary.md) and [x](/x.md).\n"
  )
  val shared = Map("glossary.md" -> "---\ntype: Glossary\ntitle: Glossary\ndescription: The words.\n---\n\nWords.\n")

  val knowledge: Result[OkfError, Knowledge] =
    for
      acmeBundle   <- Bundle.parse("acme", tables)
      sharedBundle <- Bundle.parse("shared", shared)
      acme         <- BundleLabel.parse("acme")
      common       <- BundleLabel.parse("shared")
      acmeRoot     <- StorePath.parse("kb/acme")
      commonRoot   <- StorePath.parse("kb/shared")
      all          <- Knowledge(Chunk(Placed(acme, acmeRoot, acmeBundle), Placed(common, commonRoot, sharedBundle)))
    yield all

  val report: Result[OkfError, Report < Sync] =
    knowledge.map(all => Okf.validate(all, Chunk(RuleSets.okfV03Conformance, RuleSets.advisory)))

  val noOwner: Result[OkfError, RuleSet] =
    RuleName.parse("concept-no-owner").map { name =>
      val rule = Rule(
        name,
        Severity.Warning,
        context =>
          context.knowledge.concepts.collect {
            case (placed, concept) if !concept.frontmatter.extensions.contains("owner") =>
              Issue.at(placed.key(concept), "the concept has no `owner`")
          }
      )
      RuleSet("acme", Chunk(rule))
    }

  private val teamPack: String =
    """pack: team-decisions
      |vocabulary:
      |  - { key: owner, description: The team that owns the decision }
      |rules:
      |  - name: decision-needs-owner
      |    severity: error
      |    select: { type: Decision }
      |    require: { fields: [owner] }
      |  - name: unique-decision-titles
      |    select: { type: Decision }
      |    unique: title
      |tests:
      |  - fixture: fixtures/missing-owner
      |    expect:
      |      - { rule: decision-needs-owner, path: /decisions/0001.md }
      |""".stripMargin

  val decisions = Map(
    "decisions/0001.md" -> "---\ntype: Decision\ntitle: Use YAML\n---\n\nWe use YAML.\n",
    "decisions/0002.md" -> "---\ntype: Decision\ntitle: Use Kyo\nowner: data\n---\n\nWe use Kyo.\n"
  )

  def checked(packText: String): Result[OkfError, Report] =
    for
      bundle    <- Bundle.parse("design", decisions)
      design    <- BundleLabel.parse("design")
      knowledge <- Knowledge(Chunk(Placed(design, StorePath.root, bundle)))
      origin    <- PackOrigin.parse("rules/decisions.yaml")
      pack = PackLoad.read(origin, packText)
    yield Okf.validateAt(Instant.Epoch, knowledge, Chunk(RuleSets.okfV03Conformance), profiles = Chunk(pack.profile))

  def layered(packText: String): Result[OkfError, RulePlan] =
    for
      origin   <- PackOrigin.parse("rules/decisions.yaml")
      design   <- BundleLabel.parse("design")
      titles   <- RuleName.parse("unique-decision-titles")
      linkRule <- RuleName.parse("link-broken")
      house = RuleSource.FromPack(PackLoad.read(origin, packText))
    yield RulePlan.merge(
      base = Chunk(RuleSets.okfV03Conformance, RuleSets.advisory),
      policy = PolicyLayer(sources = Chunk(house), severities = Chunk(linkRule -> Severity.Error)),
      layers = Chunk(
        RuleLayer.ForBundle(design, severities = Chunk(titles -> Severity.Error)),
        RuleLayer.CommandLine(disabled = Chunk(titles))
      )
    )

  val adr = Map(
    "index.md"              -> "---\nokf_version: \"0.3\"\nrecord_prefixes: {UI: Screens}\n---\n\n# Decisions\n",
    "0001-use-csv.md"       -> "---\ntype: Decision Record\nstate: Superseded\nsuperseded_by: /0002-use-yaml.md\n---\n",
    "0002-use-yaml.md"      -> "---\ntype: Decision Record\nstate: Accepted\n---\n",
    "UI-0001-local-host.md" -> "---\ntype: Decision Record\nstate: Accepted\nformer_ids: [\"0003\"]\n---\n"
  )

  val records: Result[OkfError, BundleRecords] =
    for
      register <- Register.of(
        name = "decisions",
        conceptType = "Decision Record",
        states = Chunk("Proposed", "Accepted", "Superseded"),
        supersededStates = Chunk("Superseded"),
        supersedesKey = Present("supersedes"),
        prefixesKey = Present("record_prefixes"),
        formerIdsKey = Present("former_ids")
      )
      bundle <- Bundle.parse("adr", adr)
      label  <- BundleLabel.parse("adr")
    yield register.in(Placed(label, StorePath.root, bundle))

  private def shown(report: Report): List[String] =
    report.findings.map { finding =>
      val subject = finding.subject.document.map(_.show).getOrElse("")
      (Chunk(
        finding.severity.show,
        subject
      ) ++ finding.line.map(_.toString).toChunk :+ finding.rule.value).mkString(" ")
    }.toList

  "the README" - {
    "shows the findings of its example" in
      Fixtures.get(report).map(found =>
        assert(
          shown(found) ==
            List("warn acme:/orders.md 1 concept-missing-description", "warn acme:/orders.md 6 link-broken")
        )
      )
    "shows a rule that runs" in {
      val found = Okf.validateAt(Instant.Epoch, Fixtures.get(knowledge), Chunk(Fixtures.get(noOwner)))
      assert(shown(found) == List("warn acme:/orders.md concept-no-owner", "warn shared:/glossary.md concept-no-owner"))
    }
    "shows the finding of its pack" in
      assert(shown(Fixtures.get(checked(teamPack))) == List("error design:/decisions/0001.md decision-needs-owner"))
    "shows a pack whose test case passes" in {
      val pack = PackFixtures.pack(teamPack)
      assert(pack.tests(0).compare(pack, Fixtures.get(checked(teamPack)).findings).passed)
    }
    "shows the records of its register" in {
      val found  = Fixtures.get(records)
      val issues = found.supersessionIssues.map {
        case SupersessionIssue.OneWay(from, to, missing) => (from.show, to.show, missing.value)
        case other                                       => (other.toString, "", "")
      }
      assert(found.records.map(_.show) == Chunk("0001", "0002", "UI-0001"))
      assert(found.unregistered.isEmpty)
      assert(issues == Chunk(("0001", "0002", "supersedes")))
      val host = found.records.filter(_.show == "UI-0001")
      assert(found.find("ui-1") == Fixtures.found(host(0).id.map(FoundRecords.ById(_, host))))
      assert(found.find("3") == Fixtures.found(found.register.readId("0003").map(FoundRecords.ByFormerId(_, host))))
      assert(found.nextId(Absent).show == "0004")
    }
    "shows the finding of its merge" in
      assert(
        Fixtures.get(layered(teamPack)).findings.map(finding =>
          s"${finding.severity.show} ${finding.rule.value} ${finding.message}"
        ) == Chunk(
          "warn rule-override-refused the command line cannot turn off `unique-decision-titles`: " +
            "the configuration does not mark it as overridable"
        )
      )
  }
