# morphir-knowledge-okf

A published library that reads [Open Knowledge Format](https://github.com/open-knowledge-format/open-knowledge-format)
bundles as a v0.3 consumer. `Concept.parse` reads a whole document through `morphir-langkit-markdown` under
`Okf.markdownProfile`, the dialect of OKF §4.2: CommonMark, GFM tables, footnotes and a YAML frontmatter fence. It then
decodes the raw block the parser hands back; okf owns the decoding, not the split. `Bundle.parse` loads an in-memory map of bundle-relative paths. GitHub ingest maps issues, pull requests, and
discussions from `morphir-connector-github` onto concepts.

`Bundle.parse` sorts the files by the rules of OKF §3:

| File | Where it goes |
| --- | --- |
| `index.md` at the root | `index`, and its frontmatter gives `metadata`. Both are optional. |
| `index.md` in a directory | `subIndexes` |
| `log.md` | `logs` |
| Another `.md` file with a non-empty `type` | `concepts` |
| Another `.md` file, such as `README.md` | `skipped` |
| A `.md` file whose frontmatter is not a YAML mapping, or whose Markdown does not parse | `invalid`, with its error |
| A file whose name does not end in `.md` | `assets` |
| A file under a path segment that starts with `.` | Nowhere. It is not part of the bundle. |

Frontmatter is read leniently, as §11.2 requires. A null, an empty string and an empty list are absent, and one item is
a list with one item. `Frontmatter.extensions` holds every top-level key that the library does not model, and
`Concept.warnings` lists the values that do not have the shape OKF defines. `Bundle.resolve` resolves a path field such
as `superseded_by`.

A footnote whose label is the `id` of a `sources` entry cites that source (§5.1). `Concept.citations` lists every
footnote reference with its line and the source it names, and `Concept.citedSources` lists each cited source once.

## Walk and validate bundles

```scala
import kyo.*
import morphir.knowledge.okf.*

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

// The findings of the report, in order:
//   warn acme:/orders.md 1 concept-missing-description
//   warn acme:/orders.md 6 link-broken
```

`Knowledge` gives each bundle a label and a root directory in one store, so that a link such as
`../shared/glossary.md` resolves to a document of another bundle. A `DocKey` is a label and a path that starts with `/`.
`Knowledge.withOthers` names files and directories of the store that are in no bundle, such as `AGENTS.md`. A link to one
of them is not broken. `Knowledge.pathOf` gives the place of a document in the store.

`Graph.build(knowledge)` gives the links: `outbound`, `backlinks`, `broken`, `brokenLinksTo`, `orphans`, `related` and
`supersession`.

`Okf.validate` reads the time from Kyo's `Clock`. `Okf.validateAt` takes an instant and needs no effect. A `Report` can
count its findings, say whether it fails, and be restricted to some documents or merged with other reports. A
`ValidationConfig` changes the severity of a rule or turns it off, by name. The scaladoc of `RuleSets` lists the rules,
and the scaladoc of `Okf` lists the findings about the run itself, such as `rule-failed`.

A `Rule` is a name, a default severity and a pure function from a `ValidationContext` to issues:

```scala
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
```

### Profiles

A `Profile` is a trait with a default for everything but its name. Pass the same profiles to `Bundle.load` and to
`Okf.validate`.

| Hook | When it is called | How often | What a failure drops |
| --- | --- | --- | --- |
| `vocabulary`, `bundleKeys`, `ruleSets`, `severities` | at the start of `validate`, or in `RulePlan.merge` | one time for each profile | everything from that hook |
| `treatsAsAsset(path)` | in `Bundle.load` | one time for each Markdown file | the answer for that file |
| `relations(bundle, document)` | in `Graph.build` | one time for each readable document | the links for that document |

A hook fails when it throws, and when it gives a rule name that is not kebab case or a key that cannot be a frontmatter
key. Each profile and hook that failed gives one `profile-invalid` error, and everything else runs. The failures of
`treatsAsAsset` travel in `Bundle.profileFailures`.

### Rule packs

A rule pack is a set of rules in a YAML file, for a team that wants its own rules without Scala code:

```yaml
pack: team-decisions
vocabulary:
  - { key: owner, description: The team that owns the decision }
rules:
  - name: decision-needs-owner
    severity: error
    select: { type: Decision }
    require: { fields: [owner] }
  - name: unique-decision-titles
    select: { type: Decision }
    unique: title
tests:
  - fixture: fixtures/missing-owner
    expect:
      - { rule: decision-needs-owner, path: /decisions/0001.md }
```

The format is that of mission-control v0.3.0, and its
[documentation](https://github.com/moonrockz/mission-control/blob/v0.3.0/pkgs/okf/packs/README.mbt.md) describes every
key. `MissionControlParityTests` pins the behavior: it has the 34 pack tests of mission-control, with their results. The
table of differences below has what those tests do not cover.

A rule has a `name`, and can have a `description`, a `severity` (`error`, `warn` or `info`; the default is `warn`) and a
`select`. The keys `type`, `status`, `tag` and `bundle` of a selector have their own meaning, and any other key is a
frontmatter field. A concept must match all of them, and letter case does not count. A rule without `select` applies to
every concept. A rule has exactly one check:

| Check | What it reports |
| --- | --- |
| `require: { fields: [a, b] }` | each field without a value |
| `field: status` with `one-of: [a, b]` | each value that is not in the list |
| `links: { to: SELECTOR, min: 1, max: 2 }` | a concept that links to too few or too many documents that the selector matches. `min` is 1 and `max` has no limit by default. |
| `unique: title` | each concept that shares a value with another selected concept |
| `section: Consequences` | a concept without that heading |

A pack runs as a profile. The library reads no files, so the caller gives the text, and a path for the reports:

```scala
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

// The findings with the pack above:
//   error design:/decisions/0001.md decision-needs-owner
```

`RulePack.parse` gives the pack or a `PackError`, with the problem and its line. Every key that the format does not
define is an error. `PackLoad.read` never fails: a pack that does not parse has a profile that reports
`rule-pack-invalid`, and the other packs still run.

To run a test case of a pack, read the bundle at `PackTest.fixturePath`, validate it with the pack, and give the findings
to `PackTest.compare`. Only findings of the rules of the pack count.

### Layers

`RulePlan.merge` combines the rules of several places. The order is always the base rules, the policy root, the bundle
layers and the command line:

```scala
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

// The findings of the merge:
//   warn rule-override-refused the command line cannot turn off `unique-decision-titles`: the configuration does not mark it as overridable
```

Pass the plan to `Okf.validate` in place of the rule sets, the configuration and the profiles. `RulePlan.profiles` gives
the profiles of all layers, for `Bundle.load` and `Graph.build`.

- The policy root can change every rule, without a finding.
- A layer below it can add rules and raise a severity. It can lower a severity or turn a rule off only when the rule is
  overridable: a base rule, a name in `PolicyLayer.overridable`, or a rule with `overridable: true` in a pack of the
  policy root. Anything else gives a `rule-override-refused` warning and changes nothing. A rule that is turned off gives
  `rule-disabled`.
- The first definition of a rule name counts. To change an inherited rule, a pack defines a rule with another name and
  `replaces: the-inherited-rule`.
- A bundle layer is about its own bundle. Its rules select only concepts of the bundle, so `unique` compares only those,
  but `links` still counts documents of other bundles. Its vocabulary is known only in the bundle, and its severities and
  disabled rules apply only to findings about the bundle.

`RulePlan.forBundle` lists the rules of a bundle, each with its severity, the layer that set it, the layer that defines
the rule, and what replaced it or turned it off.

### Registers

A `Register` reads the concepts of one type as records with an id and a state, such as decision records. It gives facts,
and a profile can make findings from them:

```scala
val adr = Map(
  "index.md" -> "---\nokf_version: \"0.3\"\nrecord_prefixes: {UI: Screens}\n---\n\n# Decisions\n",
  "0001-use-csv.md" -> "---\ntype: Decision Record\nstate: Superseded\nsuperseded_by: /0002-use-yaml.md\n---\n",
  "0002-use-yaml.md" -> "---\ntype: Decision Record\nstate: Accepted\n---\n",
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

// records.map(_.records.map(_.show))      Chunk("0001", "0002", "UI-0001")
// records.map(_.supersessionIssues)       0001 names 0002 in superseded_by, and 0002 does not have it in supersedes
// records.map(_.find("ui-1"))             FoundRecords.ById with UI-0001
// records.map(_.find("3"))                FoundRecords.ByFormerId with UI-0001
// records.map(_.nextId(Absent))           0004, because UI-0001 had 0003
```

- The id is at the start of the file name: a number, or a prefix in upper case and a number. The words after it are not a
  part of the id.
- The register can name a key of the root index that registers the prefixes of the bundle. `unregistered` lists the
  records with another prefix.
- `successor` reads `superseded_by`, which is a path or a complete id. `predecessors` reads the key that the register
  names, where an entry is an id or a file name without `.md`. Both say what was written, and whether it names no record,
  one record or several.
- A record that gets a new id can keep the old one in the key that the register names for former ids. A former id is
  only for a person who searches. It is no duplicate of the id of another record, and `successor` and `predecessors` do
  not look at it.
- `find` reads an id as a person writes it, such as `ui-1`, or a file name without `.md`. A record that has the id now
  comes before one that had it.
- All answers are about one register in one bundle. `Register.in` can leave out concepts. A host with its own type for a
  record can use `Register.find` and `Register.nextId`, which take any type and its `RecordNames`.

### Differences from mission-control

The model, the rule names and the default severities are those of `pkgs/okf` in
[moonrockz/mission-control](https://github.com/moonrockz/mission-control) v0.3.0. These points differ:

| Point | mission-control | Here | Why |
| --- | --- | --- | --- |
| Profile conflicts | `profile_conflicts()` returns them | also a `profile-conflict` finding, for descriptions and bundle keys too | A caller who only reads the report must not miss them. |
| Rule exceptions | a rule cannot throw by accident | a `rule-failed` finding | One bad rule must not hide the others. |
| Clock | a `&Clock` parameter | Kyo's `Clock`, or `validateAt` | This is the idiom of Kyo modules. |
| Rule sets | v0.2 and v0.3 conformance, and advisory rules for trust, computations and references | v0.3 conformance, and advisory rules for the fields that the library models | The other names stay reserved for the same meaning. `superseded_by` to a missing file has no rule here. `Graph.supersession` reports it. |
| Index structure (§8) | conformance does not check it | conformance does not check it | This is a known gap in both: OKF §11.1 asks an index to agree with §8, and a root index with only prose passes. |
| Link to a directory | broken | valid, `Target.Directory` | OKF §6.1 says that it is valid, and the example of §8 has one. |
| Link to a file outside the bundles | a resolver of the caller can know it | the caller names the paths that exist, with `Knowledge.withOthers` | A rule must not do I/O. |
| Document with invalid frontmatter | the other rules also see it | only `frontmatter-invalid` reports it, and links to it are not broken | Its body is not available. |
| Duplicate frontmatter keys | `frontmatter-invalid` | the last value counts, and the advisory rule `frontmatter-duplicate-key` reports the key | OKF §4 lets a consumer choose, and the other rules can still read the document. |
| `superseded_by` in a register | a record id | a path, or a record id | OKF §5.4 says that it is a path. |
| One-way supersession in a register | not a problem | `SupersessionIssue.OneWay`, when the register has a key for predecessors | A reader of the old record must find the new one. |
| Record ids | a number, or a frontmatter key | a number, also with a prefix that the bundle registers | A prefix says what a record is about, and each prefix counts on its own. |
| Transitions, reference fields and templates of a register | part of a register | not here | This library only reads. |
| Frontmatter without a closing `---` | `frontmatter-invalid` | `markdown-not-concept` | The Markdown parser sees no frontmatter block. |
| Keys without a value | can be unknown keys | never unknown keys | They are the same as absent keys (§11.2). |
| Index entries | one line of source | the whole list item, compared without markup | A description can continue on the next line. |
| SPDX expressions | no parentheses | parentheses | `MIT AND (Apache-2.0 OR BSD-3-Clause)` is valid SPDX. |
| Layers | one merge gives one list of rules, so a caller merges once for each bundle that has a layer | one merge gives the rules of each bundle | A bundle layer must not change the findings about other bundles. |
| Rules in code on a bundle layer | run over every bundle | see only the documents of the bundle | They have the scope of the rules of a pack. |
| `select: { bundle: x }` and a bundle layer for `x` | both also match a bundle with the label `group/x` | only the selector does | A layer is for exactly one bundle. |
| A severity or `disabled` in the policy root, for a rule that a lower layer adds | applies at the end, after the changes of the lower layers | applies when the rule is added | A lower layer can still make the rule stricter, and the plan shows who set the severity. |
| `require` for a field with a mapping | the field has no value | the field has a value | `sources: [{ resource: a }]` is not empty. |
| Expected findings with and without a line | each takes the first finding that fits, in the order of the pack | those with a line choose first | A run that can meet every expectation must pass. |
| Line of a second rule with the same name | the start of the rule | the line of its `name` | It is the key at fault. |
| Files under a path that starts with `.` | a profile can make an asset of one | never part of the bundle | OKF §3.2 says so. |

## Other modules

[`morphir/knowledge/hosting`](../hosting/README.md) reads a knowledge base from a disk or another source and checks it with
this library. The check commands of the kb tool (`tools/kb`) use it. The other commands of that tool have their own
SnakeYAML-backed model. This module decodes frontmatter with Kyo's `kyo-schema` and `kyo-schema-yaml`.

The sibling `morphir/knowledge/logic` module provides MicroKanren-style logic programming and is unrelated to OKF.

## Artifact

`org.finos.morphir::morphir-knowledge-okf` — JVM, Scala.js, and Scala Native.

```scala
import kyo.*
import morphir.knowledge.okf.*

val files = Map(
  "orders.md"     -> "---\ntype: Table\ntags: sales\n---\n\nOrders.\n",
  "old-orders.md" -> "---\ntype: Table\nstatus: deprecated\nsuperseded_by: orders.md\n---\n\nOld orders.\n",
  "README.md"     -> "# Read me\n"
)

Bundle.parse("acme", files).map { bundle =>
  bundle.concepts.filter(_.isCurrent).map(_.path) // Chunk("orders.md")
}
```
