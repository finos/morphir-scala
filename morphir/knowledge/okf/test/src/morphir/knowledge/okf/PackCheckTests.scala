package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*
import morphir.knowledge.okf.PackFixtures.*

class PackCheckTests extends Test[Any]:

  private def decision(fields: String, body: String = "Body."): String =
    concept(s"type: Decision${if fields.isEmpty then "" else s"\n$fields"}", body)

  private def run(knowledge: Knowledge, profiles: Chunk[Profile], ruleSets: RuleSet*): Report =
    Okf.validateAt(Instant.Epoch, knowledge, Chunk.from(ruleSets), profiles = profiles)

  /** What the rule `r` with this body reports, as document, line and message. */
  private def found(body: String, knowledge: Knowledge): List[(String, Maybe[Int], String)] =
    run(knowledge, Chunk(pack(oneRule(body)).profile)).ofRule(rule("r")).map(finding =>
      (finding.subject.document.map(_.show).getOrElse("?"), finding.line, finding.message)
    ).toList

  private def documents(body: String, knowledge: Knowledge): List[String] = found(body, knowledge).map(_._1)

  "a selector" - {

    val mixed = knowledge(
      placed(
        "a/design",
        "kb/design",
        "accepted.md" -> decision("status: Accepted\ntags: [API, x]\nowner: Data"),
        "stable.md"   -> decision("tags: api"),
        "note.md"     -> concept("type: note\nowner: [data, ops]"),
        "README.md"   -> "# Read me\n",
        "index.md"    -> "# Index\n"
      ),
      placed("ops", "kb/ops", "accepted.md" -> decision("status: accepted\nid: 007"))
    )

    def selected(select: String): List[String] = documents(s"    select: $select\n    section: None\n", mixed)

    "applies to a concept only when every key matches" in
      assert(selected("{ type: Decision, status: accepted }") == List("a/design:/accepted.md", "ops:/accepted.md"))
    "that is absent selects every concept, and nothing else" in
      assert(
        documents("    section: None\n", mixed) ==
          List("a/design:/accepted.md", "a/design:/note.md", "a/design:/stable.md", "ops:/accepted.md")
      )
    "compares without letter case" in {
      assert(selected("{ type: NOTE }") == List("a/design:/note.md"))
      assert(selected("{ tag: Api }") == List("a/design:/accepted.md", "a/design:/stable.md"))
      assert(selected("{ status: ACCEPTED, owner: data }") == List("a/design:/accepted.md"))
    }
    "reads an absent status as stable" in
      assert(selected("{ status: stable }") == List("a/design:/note.md", "a/design:/stable.md"))
    "matches a bundle by its label, or by the last part of it" in {
      assert(selected("{ bundle: ops }") == List("ops:/accepted.md"))
      assert(selected("{ bundle: A/Design, type: note }") == List("a/design:/note.md"))
      assert(selected("{ bundle: design, type: note }") == List("a/design:/note.md"))
      assert(selected("{ bundle: b/design }") == Nil)
    }
    "matches a field by its value as written, or by a value of its list" in {
      assert(selected("{ owner: ops }") == List("a/design:/note.md"))
      assert(selected("{ id: 007 }") == List("ops:/accepted.md"))
      assert(selected("{ id: 7 }") == Nil)
    }
  }

  "require" - {

    val rule = "    select: { type: Decision }\n    require: { fields: [owner, status] }\n"

    "reports each key that a concept lacks" in
      assert(
        found(rule, acme("a.md" -> decision("status: draft"), "b.md" -> decision(""), "c.md" -> concept("type: X"))) ==
          List(
            ("acme:/a.md", Absent, "the concept has no `owner`"),
            ("acme:/b.md", Absent, "the concept has no `owner`"),
            ("acme:/b.md", Absent, "the concept has no `status`")
          )
      )
    "reports an empty value" in {
      val empty = Chunk("", "\"\"", "~", "[]", "\" \"", "[\"\", ~]", "{}")
      val files = empty.zipWithIndex.map((value, index) => s"$index.md" -> decision(s"owner: $value\nstatus: draft"))
      assert(documents(rule, acme(files*)).length == empty.length)
    }
    "accepts any other value" in {
      val values = Chunk("data", "0", "false", "[data]", "{ name: data }", "[{ name: data }]")
      val files  = values.zipWithIndex.map((value, index) => s"$index.md" -> decision(s"owner: $value\nstatus: x"))
      assert(documents(rule, acme(files*)) == Nil)
    }
    "reads the fields that the library models" in {
      val fields = "    require: { fields: [type, title, description, resource, tags, sources, superseded_by] }\n"
      val full   =
        "type: T\ntitle: T\ndescription: D\nresource: R\ntags: t\nsources: {resource: r}\nsuperseded_by: /a.md"
      assert(documents(fields, acme("a.md" -> concept(full))) == Nil)
      assert(documents(fields, acme("a.md" -> concept("type: T"))).length == 6)
    }
    "reads a concept that was not parsed from frontmatter" in {
      val made  = get(Bundle.parse("acme", Map("a.md" -> "Body.\n"))).skipped(0)
      val typed = made.copy(
        frontmatter =
          Frontmatter(
            `type` = Present("T"),
            title = Present("A"),
            extensions = Map("id" -> Structure.Value.Integer(7))
          ),
        kind = DocKind.Concept
      )
      val bundle = get(Bundle.parse("acme", Map.empty)).copy(concepts = Chunk(typed))
      val all    = knowledge(Placed(label("acme"), store("kb"), bundle))
      assert(found("    require: { fields: [title, id, tags] }\n", all).map(_._3) == List("the concept has no `tags`"))
      assert(documents("    select: { id: 7 }\n    section: A\n", all).length == 1)
    }
  }

  "one-of" - {
    "names the value and the allowed values, with the line" in
      assert(
        found(
          "    select: { type: Decision }\n    field: status\n    one-of: [proposed, accepted]\n",
          acme(
            "a.md" -> decision("title: A\nstatus: rejected"),
            "b.md" -> decision("status: ACCEPTED"),
            "c.md" ->
              decision("")
          )
        ) == List(("acme:/a.md", Present(4), "`status` is `rejected`, which is not one of proposed, accepted"))
      )
    "reports each bad value of a list" in
      assert(
        found("    field: tags\n    one-of: [a, b]\n", acme("a.md" -> decision("tags: [a, x, y]"))).map(_._3) ==
          List("`tags` is `x`, which is not one of a, b", "`tags` is `y`, which is not one of a, b")
      )
    "compares values as written" in
      assert(
        documents(
          "    field: version\n    one-of: [1.0, 007]\n",
          acme("a.md" -> decision("version: 1.0"), "b.md" -> decision("version: 007"), "c.md" -> decision("version: 1"))
        ) == List("acme:/c.md")
      )
  }

  "links" - {

    val intents = Seq("i1.md" -> concept("type: Intent"), "i2.md" -> concept("type: Intent"))

    "reports a concept that links to too few documents" in
      assert(
        found(
          "    select: { type: Decision }\n    links: { to: { type: Intent } }\n",
          acme(intents ++ Seq(
            "none.md" -> decision("", "[itself](none.md) and [missing](x.md)"),
            "one.md"  -> decision("", "[i1](i1.md) and [i1 again](/i1.md#why)")
          )*)
        ) == List(("acme:/none.md", Absent, "the concept links to 0 matching documents, and the rule needs at least 1"))
      )
    "reports a concept that links to too many documents, and counts each one time" in {
      val both                 = decision("", "[i1](i1.md), [i1](/i1.md) and [i2](i2.md)")
      def message(min: String) =
        found(
          s"    select: { type: Decision }\n    links: { to: { type: Intent }, $min }\n",
          acme(intents :+
            ("two.md" -> both)*)
        ).map(_._3)
      assert(message("max: 1") == List("the concept links to 2 matching documents, and the rule needs 1"))
      assert(message("min: 0, max: 1") == List("the concept links to 2 matching documents, and the rule needs 0 to 1"))
      assert(message("min: 2, max: 2") == Nil)
    }
    "counts documents of other bundles, and links from frontmatter" in {
      val all = knowledge(
        placed(
          "a",
          "kb/a",
          "x.md" -> decision("", "[i](../b/i.md)"),
          "y.md" -> decision("status: deprecated\nsuperseded_by: x.md"),
          "z.md" -> decision("")
        ),
        placed("b", "kb/b", "i.md" -> concept("type: Intent"))
      )
      assert(documents("    select: { type: Decision }\n    links: { to: {} }\n", all) == List("a:/z.md"))
    }
  }

  "unique" - {

    val titles = "    select: { type: Decision }\n    unique: title\n"

    "reports each concept of a group, and names the others" in
      assert(
        found(
          titles,
          knowledge(
            placed(
              "a",
              "kb/a",
              "1.md" -> decision("title: Use YAML"),
              "2.md" -> decision("title: use yaml"),
              "3.md" ->
                decision("title: Use TOML"),
              "4.md" ->
                concept("type: X\ntitle: Use YAML")
            ),
            placed("b", "kb/b", "1.md" -> decision("status: draft\ntitle: USE YAML"))
          )
        ) == List(
          ("a:/1.md", Present(3), "`title` `use yaml` is also used by /2.md, b:/1.md"),
          ("a:/2.md", Present(3), "`title` `use yaml` is also used by /1.md, b:/1.md"),
          ("b:/1.md", Present(4), "`title` `use yaml` is also used by a:/1.md, a:/2.md")
        )
      )
    "does not count a value that one concept has two times, or no value" in
      assert(documents("    unique: tags\n", acme("a.md" -> decision("tags: [A, a]"), "b.md" -> decision(""))) == Nil)
  }

  "section" - {
    "reports a concept without the heading" in
      assert(
        found(
          "    section: Consequences\n",
          acme(
            "a.md" -> decision("", "# A\n\n### *Consequences*\n\nNone."),
            "b.md" -> decision("", "# B\n\nconsequences\n============\n"),
            "c.md" -> decision("", "# C\n\n## Consequences of it\n\n```\n# Consequences\n```")
          )
        ) == List(("acme:/c.md", Absent, "the concept has no `Consequences` section"))
      )
  }

  "a pack as a profile" - {

    val team = pack(specExample)

    "has the name, the vocabulary and the rules of the pack" in {
      assert(team.profile.name == "team-decisions")
      assert(team.profile.vocabulary == team.vocabulary)
      assert(team.profile.ruleSets.map(set => (set.name, set.rules.map(rule => (rule.name, rule.severity)))) ==
        Chunk(("team-decisions", team.rules.map(rule => (rule.name, rule.severity)))))
    }
    "makes its vocabulary known" in {
      val owned                       = acme("a.md" -> decision("owner: data\nstatus: stable\nreviewer: ops"))
      def unknown(profiles: Profile*) =
        run(owned, Chunk.from(profiles), RuleSets.advisory).ofRule(rule("frontmatter-unknown-key")).map(_.message)
      def message(key: String) = s"the key `$key` is not in the OKF or profile vocabulary"
      assert(unknown() == Chunk(message("owner"), message("reviewer")))
      assert(unknown(team.profile) == Chunk(message("reviewer")))
    }
    "is the subject of a conflict with another pack" in {
      val other   = get(RulePack.parse(packOrigin("b.yaml"), "pack: b\nvocabulary:\n  - key: owner\n"))
      val finding = run(acme(), Chunk(team.profile, other.profile)).findings(0)
      assert((finding.rule, finding.subject) == (rule("profile-conflict"), FindingSubject.Pack("b.yaml")))
      assert(
        finding.message == "the profiles `team-decisions` and `b` define the key `owner` differently"
      )
    }
  }

  "PackLoad" - {

    val bad  = PackLoad.read(packOrigin("rules/bad.yaml"), "pack: bad\nrules:\n  - name: Bad_Name\n    section: A\n")
    val good = PackLoad.read(origin, oneRule("    section: Context\n"))

    "gives the pack, or the error" in {
      assert(good == PackLoad.Loaded(pack(oneRule("    section: Context\n"))))
      assert(bad == PackLoad.Invalid(
        packOrigin("rules/bad.yaml"),
        PackError(3, PackProblem.InvalidRuleName("Bad_Name"))
      ))
    }
    "reports an invalid pack and keeps the rules of the others" in {
      val findings = run(acme("a.md" -> decision("")), Chunk(bad.profile, good.profile)).findings
      assert(
        findings.map(finding => (finding.severity, finding.rule.value, finding.subject, finding.line)) == Chunk(
          (Severity.Error, "rule-pack-invalid", FindingSubject.Pack("rules/bad.yaml"), Present(3)),
          (Severity.Warning, "r", FindingSubject.Document(key("acme", "/a.md")), Absent)
        )
      )
      assert(findings(0).message == "`Bad_Name` is not a rule name in kebab case")
    }
    "can hold a file that the caller could not read" in {
      val unread = PackLoad.Invalid(packOrigin("x.yaml"), PackError(1, PackProblem.Unreadable("no such file")))
      assert(run(acme(), Chunk(unread.profile)).findings.map(_.message) ==
        Chunk("the pack file cannot be read: no such file"))
    }
    "lets the configuration change rule-pack-invalid, also when every pack is valid" in {
      val config                 = ValidationConfig(Map(rule("rule-pack-invalid") -> Severity.Info))
      def report(load: PackLoad) =
        Okf.validateAt(Instant.Epoch, acme(), Chunk.empty, config, Chunk(load.profile)).findings.map(_.severity)
      assert(report(bad) == Chunk(Severity.Info))
      assert(report(good) == Chunk.empty)
    }
  }
