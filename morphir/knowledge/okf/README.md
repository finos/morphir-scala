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
| `vocabulary`, `bundleKeys`, `ruleSets`, `severities` | at the start of `validate` | one time for each profile | everything from that hook |
| `treatsAsAsset(path)` | in `Bundle.load` | one time for each Markdown file | the answer for that file |
| `relations(bundle, document)` | in `Graph.build` | one time for each readable document | the links for that document |

A hook fails when it throws, and when it gives a rule name that is not kebab case or a key that cannot be a frontmatter
key. Each profile and hook that failed gives one `profile-invalid` error, and everything else runs. The failures of
`treatsAsAsset` travel in `Bundle.profileFailures`.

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
| Link to a file outside the bundles | a resolver of the caller can know it | broken, unless it is a stray of the `Knowledge` | The library does no I/O, and has no resolver yet. |
| Document with invalid frontmatter | the other rules also see it | only `frontmatter-invalid` reports it, and links to it are not broken | Its body is not available. |
| Duplicate frontmatter keys | `frontmatter-invalid` | the last value counts | OKF §4 lets a consumer choose. |
| Frontmatter without a closing `---` | `frontmatter-invalid` | `markdown-not-concept` | The Markdown parser sees no frontmatter block. |
| Keys without a value | can be unknown keys | never unknown keys | They are the same as absent keys (§11.2). |
| Index entries | one line of source | the whole list item, compared without markup | A description can continue on the next line. |
| SPDX expressions | no parentheses | parentheses | `MIT AND (Apache-2.0 OR BSD-3-Clause)` is valid SPDX. |
| Files under a path that starts with `.` | a profile can make an asset of one | never part of the bundle | OKF §3.2 says so. |

## Other modules

The kb skill (`.claude/skills/kb`) does not use this library. It has its own SnakeYAML-backed model. This module decodes
frontmatter with Kyo's `kyo-schema` and `kyo-schema-yaml`.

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
