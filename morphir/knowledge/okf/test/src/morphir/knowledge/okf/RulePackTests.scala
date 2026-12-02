package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*
import morphir.knowledge.okf.PackFixtures.*

class RulePackTests extends Test[Any]:

  private def onlyRule(body: String): PackRule = pack(oneRule(body)).rules(0)

  private val isDecision: Selector = Selector(Chunk(Filter.TypeIs("Decision")))

  "RulePack.parse" - {
    "reads the example of the specification" in {
      val read = pack(specExample)
      assert(read.name == "team-decisions")
      assert(read.origin == origin)
      assert(read.vocabulary == Chunk(KeyDefinition("owner", description = "The team that owns the decision")))
      assert(read.rules.map(_.name.value) == Chunk("decision-needs-owner", "unique-decision-titles"))
      assert(read.tests.length == 1)
    }
    "reads every key of the format example of mission-control" in {
      val read = pack(formatExample)
      assert(read.name == "team-decisions")
      assert(read.description == Present("Rules for decision records"))
      assert(
        read.vocabulary == Chunk(KeyDefinition("owner", Chunk("platform", "data"), "The team that owns the decision"))
      )
      assert(
        read.rules == Chunk(
          PackRule(
            name = rule("decision-needs-owner"),
            severity = Severity.Error,
            description = Present("Each decision names its owner."),
            selector = isDecision,
            check = PackCheck.Require(Chunk(field("owner"))),
            overridable = false,
            replaces = Present(rule("other-rule")),
            line = 8
          )
        )
      )
      val expected = ExpectedFinding(rule("decision-needs-owner"), "/decisions/0001.md", Present(1))
      assert(read.tests == Chunk(PackTest("fixtures/missing-owner", Chunk(expected), 16)))
    }
    "reads a pack with nothing but a name" in {
      val read = pack("pack: p\nrules:\nvocabulary: []\n")
      assert(read.rules.isEmpty && read.vocabulary.isEmpty && read.tests.isEmpty)
    }
    "reads Windows line ends and a byte order mark" in
      assert(pack(s"﻿${specExample.replace("\n", "\r\n")}") == pack(specExample))
    "reads a pack that is one flow mapping" in
      assert(
        pack("{pack: p, rules: [ {name: r,\n section: A} ]}").rules.map(r => (r.name.value, r.line)) == Chunk(("r", 1))
      )
    "counts the first of two equal keys, as mission-control does" in
      assert(pack("pack: p\npack: q\n").name == "p")
    "shows an error with its line" in
      assert(
        RulePack.parse(origin, "pack: p\nrulez: []\n").failure.map(_.show) ==
          Present("line 2: the key `rulez` is not part of the rule pack format")
      )
  }

  "an unknown key" - {
    "in a rule has its own line" in
      assert(refusal(oneRule("    requires: { fields: [a] }\n")) == Present((4, PackProblem.UnknownKey("requires"))))
    "that is the first key of a rule has its own line" in
      assert(refusal("pack: p\nrules:\n  - requires: x\n    name: r\n") ==
        Present((3, PackProblem.UnknownKey("requires"))))
    "in a flow mapping over several lines has its own line" in {
      val text =
        "pack: p\nrules:\n  - { name: r,\n      severity: warn,\n      requires: { fields: [a] },\n      unique: b }\n"
      assert(refusal(text) == Present((5, PackProblem.UnknownKey("requires"))))
    }
    "in a flow mapping is found behind quotes, comments and nested brackets" in {
      val text =
        "pack: p\nrules:\n  - { name: r, # requires: x }\n      description: \"a } requires: ,\n        b\",\n" +
          "      select: { type: 'It''s {',\n        tag: b },\n      requires: 1 }\n"
      assert(refusal(text) == Present((8, PackProblem.UnknownKey("requires"))))
    }
    "is an error at every place of the format" in {
      val texts = Chunk(
        "x: 1\npack: p\n"                                                                    -> 1,
        "pack: p\nvocabulary:\n  - key: a\n    x: 1\n"                                       -> 4,
        oneRule("    require:\n      fields: [a]\n      x: 1\n")                             -> 6,
        oneRule("    links:\n      to: {type: A}\n      x: 1\n")                             -> 6,
        "pack: p\ntests:\n  - fixture: f\n    x: 1\n"                                        -> 4,
        "pack: p\ntests:\n  - fixture: f\n    expect:\n      - {rule: r, path: /a, \n x: 1}" -> 6
      )
      assert(texts.map((text, _) => refusal(text)) ==
        texts.map((_, line) => Present((line, PackProblem.UnknownKey("x")))))
    }
  }

  "a rule name" - {
    "that a pack has two times is an error on the line of the second one" in {
      val text = "pack: p\nrules:\n  - name: decision-needs-owner\n    section: A\n" +
        "  - section: B\n    name: decision-needs-owner\n"
      assert(refusal(text) == Present((6, PackProblem.DuplicateRule(rule("decision-needs-owner")))))
      assert(refusal(text).map(_._2.show) == Present("the rule `decision-needs-owner` is defined two times"))
    }
    "that a flow mapping has is an error on its line too" in {
      val text = "pack: p\nrules: [ { name: a, section: A },\n  { section: B,\n    name: a } ]\n"
      assert(refusal(text) == Present((4, PackProblem.DuplicateRule(rule("a")))))
    }
    "must be there, must not be empty, and must be in kebab case" in {
      assert(refusal("pack: p\nrules:\n  - section: A\n") == Present((3, PackProblem.MissingKey("name"))))
      assert(refusal("pack: p\nrules:\n  - name:\n    section: A\n") == Present((3, PackProblem.BlankText("name"))))
      assert(refusal("pack: p\nrules:\n  - name: A_b\n    section: A\n") ==
        Present((3, PackProblem.InvalidRuleName("A_b"))))
    }
  }

  "a severity" - {
    "is warning when the rule has none" in assert(onlyRule("    section: A\n").severity == Severity.Warning)
    "is error, warn or info" in {
      val read = Chunk("error", "warn", "info").map(name => onlyRule(s"    severity: $name\n    section: A\n").severity)
      assert(read == Chunk(Severity.Error, Severity.Warning, Severity.Info))
      assert(refusal(oneRule("    section: A\n    severity: warning\n")) ==
        Present((5, PackProblem.InvalidSeverity("warning"))))
    }
  }

  "a check" - {
    "can be each of the five" in {
      assert(onlyRule("    require: { fields: a }\n").check == PackCheck.Require(Chunk(field("a"))))
      assert(onlyRule("    field: a\n    one-of: [b, 1.0]\n").check == PackCheck.OneOf(field("a"), Chunk("b", "1.0")))
      assert(onlyRule("    links: { to: { type: Decision } }\n").check == PackCheck.Links(isDecision, 1, Absent))
      assert(onlyRule("    links: { to: { type: Decision }, min: 0, max: 2 }\n").check ==
        PackCheck.Links(isDecision, 0, Present(2)))
      assert(onlyRule("    unique: title\n").check == PackCheck.Unique(field("title")))
      assert(onlyRule("    section: Why now\n").check == PackCheck.Section("Why now"))
    }
    "must be there one time, or the error names the rule" in {
      assert(refusal(oneRule("    severity: warn\n")) == Present((3, PackProblem.NoCheck(rule("r")))))
      val two = refusal(oneRule("    require: { fields: [a] }\n    unique: b\n"))
      assert(two == Present((3, PackProblem.SeveralChecks(rule("r"), Chunk("require", "unique")))))
      assert(two.map(_._2.show) == Present("the rule `r` has more than one check: require, unique"))
    }
    "needs values for its keys" in {
      assert(refusal(oneRule("    require: { fields: [] }\n")) ==
        Present((4, PackProblem.WrongShape("fields", "a list that is not empty"))))
      assert(refusal(oneRule("    require:\n")) == Present((4, PackProblem.MissingKey("fields"))))
      assert(refusal(oneRule("    require: { fields: [a,\n      b c] }\n")) ==
        Present((5, PackProblem.InvalidFieldKey("b c"))))
      assert(refusal(oneRule("    field: a\n    one-of: [b,\n      {c: d}]\n")) ==
        Present((6, PackProblem.WrongShape("one-of", "a text"))))
      assert(refusal(oneRule("    links: { min: 1 }\n")) == Present((4, PackProblem.MissingKey("to"))))
    }
  }

  "a selector" - {
    "has the special keys, and any other key as a field" in {
      val selector =
        onlyRule("    select: { type: A, status: draft, tag: b, bundle: c/d, owner: e }\n    section: A\n").selector
      assert(
        selector == Selector(
          Chunk(
            Filter.TypeIs("A"),
            Filter.StatusIs(Status.Draft),
            Filter.HasTag("b"),
            Filter.InBundle(label("c/d")),
            Filter.FieldIs(field("owner"), "e")
          )
        )
      )
    }
    "is empty when the rule has none, or an empty one" in
      assert(
        Chunk("", "    select:\n", "    select: {}\n").map(select => onlyRule(s"$select    section: A\n").selector) ==
          Chunk.fill(3)(Selector())
      )
    "with a key or a value that is not valid is an error on the line of the key" in {
      assert(refusal(oneRule("    select:\n      type: A\n      b c: d\n    section: A\n")) ==
        Present((6, PackProblem.InvalidFieldKey("b c"))))
      assert(refusal(oneRule("    select: { type: A,\n      bundle: \"a:b\" }\n    section: A\n")) ==
        Present((5, PackProblem.InvalidSelectorValue("bundle", "a:b"))))
      assert(refusal(oneRule("    select: { type: [A, B] }\n    section: A\n")) ==
        Present((4, PackProblem.WrongShape("type", "a text"))))
    }
  }

  "a test case" - {
    "has bundle paths that start with a /" in {
      val text = "pack: p\ntests:\n  - fixture: f\n    expect:\n      - { rule: r, path: a/./b.md }\n"
      assert(pack(text).tests.flatMap(_.expect).map(_.path) == Chunk("/a/b.md"))
    }
    "can expect nothing" in assert(pack("pack: p\ntests:\n  - fixture: f\n").tests(0).expect.isEmpty)
    "cannot leave its bundle" in
      assert(
        refusal("pack: p\ntests:\n  - fixture: f\n    expect:\n      - rule: r\n        path: ../x.md\n") ==
          Present((6, PackProblem.InvalidBundlePath("../x.md")))
      )
  }

  "a text that is not YAML" - {
    "is an error with its line" in {
      val Present((line, PackProblem.InvalidYaml(message))) = refusal("pack: p\nrules: [unclosed\n"): @unchecked
      assert(line == 2)
      assert(message == "Unterminated flow collection")
    }
    "can be YAML with aliases" in
      assert(
        refusal("pack: &p x\nrules:\n  - name: *p\n") ==
          Present((3, PackProblem.InvalidYaml("a rule pack cannot use YAML aliases")))
      )
    "can be empty" in
      assert(Chunk("", "\n# only a comment\n", "---\n").map(refusal) == Chunk.fill(3)(Present((1, PackProblem.Empty))))
  }

  "PackOrigin" - {
    "is any path that is not blank" in {
      assert(PackOrigin.parse("../rules/a.yaml").map(_.value) == Result.succeed("../rules/a.yaml"))
      assert(PackOrigin.parse(" ") == Result.fail(OkfError.InvalidPackOrigin(" ")))
    }
  }

  "FieldKey" - {
    "is a plain key" in {
      assert(Chunk("a", "_a", "1", "x-acme.owner_id").forall(FieldKey.parse(_).isSuccess))
      assert(Chunk("", "-a", ".a", "a b", "é", "a:").forall(text =>
        FieldKey.parse(text) == Result.fail(OkfError.InvalidFieldKey(text))
      ))
    }
  }
