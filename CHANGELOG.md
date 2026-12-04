# Changelog

All notable changes to the Morphir libraries are recorded here. The topmost **undated** heading is
the shape of the next release, and it is what CI stamps on every build. Dated headings are history.

`## [Unreleased]` is optional and carries no build meaning; use it for entries not yet assigned to
a release.

## [0.5.0-M15]

## [0.5.0-M14] - 2026-12-04

### Added
- `morphir-langkit-markdown` reads and writes footnotes: `[^label]` references and `[^label]: …` definitions. Turn them
  on with `MdExtension.Footnotes`. `MdProfile.gfm` does not include them, because the GitHub Flavored Markdown
  specification does not define them; for GitHub's behavior, use `MdProfile.gfm.withExtension(MdExtension.Footnotes)`.
  The AST has `MdNode.FootnoteDefinition` and `MdNode.FootnoteReference`, the CST has the matching nodes, and the `dsl`
  has `footnote` and `footnoteRef`. The ScalaTags writer renders footnotes as cmark-gfm does, and passes its 3 footnote
  examples. The kyo-ui writer renders the same structure.
- `morphir-knowledge-okf` has `Concept.citations` and `Concept.citedSources`, which pair each footnote in a concept with
  the `sources` entry that it names.
- `morphir-knowledge-okf` walks and validates a set of Open Knowledge Format bundles. `Knowledge` places bundles in one
  store, and `Graph` holds the links between their documents: backlinks, broken links, orphans, related documents and
  supersession chains. `Okf.validate` runs rule sets and gives a `Report` of ordered findings. `RuleSets` has the OKF
  v0.3 conformance rules and advisory rules, with the rule names of mission-control v0.3.0. A `Profile` adds vocabulary,
  rules, severities, links and asset classification. The README of the module has an example, and the differences from
  mission-control.
- `morphir-knowledge-okf` reads validation rules from YAML rule packs, in the format of mission-control v0.3.0.
  `RulePack.parse` gives a pack or an error with its line, and `PackLoad` keeps an invalid pack from stopping the others.
  A pack runs as a `Profile`. `RulePlan.merge` combines a policy root, bundle layers and the command line, where a lower
  layer can only make the rules stricter unless the policy root allows more. `PackTest.compare` compares the test cases
  of a pack with a fixture run. A parity suite runs the 34 rule-pack tests of mission-control.
- `morphir-knowledge-okf` reads the concepts of one type as the records of a `Register`, such as decision records: ids,
  states, duplicate ids, successors and predecessors. An id can have a prefix, such as `UI-0002`, that the root index of
  the bundle registers. A record can keep the ids that it had before. A register finds the records that a person means by
  an id such as `ui-2`, and gives the next free id.
- `morphir-knowledge-okf` can know paths of the store that are in no bundle (`Knowledge.withOthers`), so a link to them is
  not broken. `Knowledge.pathOf` gives the place of a document in the store, `RulePlan.profiles` gives the profiles of a
  plan, and `Concept.texts` gives the text of any frontmatter key as written.
- A new artifact, `morphir-knowledge-hosting`, has the operations on a knowledge base that a tool, a desktop or a server
  needs: checks, and a new id for a record. The host supplies a `KnowledgeReader` (over memory or a disk, or its own) and a
  `SourceHistory` (over git checkouts, or none) as Kyo capabilities, and a `CheckPlan`. `RecordProfile` has the rules for
  decision records and intents. A `RecordEditor` plans a new id for one record, with every reference to
  it, and a `KnowledgeStore` writes the plan when nothing changed since. It is for the JVM, Scala.js and Scala Native.
- `kb record rekey` gives a decision record or an intent a new id, with every reference to it, and `kb intent new --prefix`
  gives a new intent the next id of an area. The root index of the bundle registers the prefixes in `record_prefixes`.
- The advisory rules of `morphir-knowledge-okf` have a new warning, `frontmatter-duplicate-key`. A document with a key
  that is there twice gives one more finding than before.

### Changed
- **Breaking (source):** `Compiler` in `morphir-langkit-markdown` has three new abstract methods, `footnoteReference`,
  `footnoteItem` and `footnotes`. Add them to each `Compiler` that you wrote. `MdNode.FlowContent` now includes
  `FootnoteDefinition`, and `MdNode.PhrasingContent` includes `FootnoteReference`. Add a case to each exhaustive match
  over these types, over `MdNode`, or over `MdCstNode`.
- The `kb` command is a module of the main build, `tools.kb`, and its launcher stays at `.claude/skills/kb/kb`. `kb check`
  and `kb intent check` run the rules of `morphir-knowledge-okf` and `morphir-knowledge-hosting`. The rule names, the JSON
  fields and the exit codes stay, and some messages and lines change. `kb check` also reports the advisory rules that it did
  not have, such as `citation-unresolved` and `log-undated-section`. `kb intent check` warns about two intents with one id.
  A relative path in `--out`, `--refs`, `--kb` or `--db` now starts at the root of the repository.
- Every `kb` command reads ids with a prefix, in any letter case, such as `ui-2` for `UI-0002`. `kb intent` commands now fail
  when two intents share the id, and list both. They took the first one before. `intent show` and `decision show` follow an id
  that a record had before.
- The OpenSpec tasks use the pinned `mission-control-tools` 0.1.1 binary instead of the copied MoonBit script.
  The repository no longer installs MoonBit, and `mise run openspec:test` is removed; use `mise run openspec:verify`.
- `mission-control-tools` moves from 0.1.1 to 0.1.3, which accepts OpenSpec 2.2 in `openspec:setup`. OpenSpec stays
  at 2.2.0. The html-design bundle gets the 0.1.2 narrative guidance for proposals, specs and designs. The agent skills
  now use the OpenSpec 2 layout: one copy in `.agents/skills/`, links in `.claude/skills/` and `.grok/skills/`, and
  the new `openspec` skill, which answers OpenSpec questions and routes requests. The copies in `.cursor/`, `.gemini/`,
  `.github/` and `.opencode/` are removed; those agents read `.agents/skills/`. On Windows, clone with
  `core.symlinks` set to `true` to get the links. The commands do not change.
- `morphir-knowledge-okf` reads bundles as an Open Knowledge Format v0.3 consumer. A bundle needs no root `index.md` and
  no `okf_version`. One unreadable document no longer fails `Bundle.parse`. Frontmatter values are read leniently: a
  null, an empty string and an empty list are absent, one item is a list with one item, and unknown top-level keys are
  kept in `Frontmatter.extensions`. Concept bodies are parsed with `Okf.markdownProfile`, so GFM tables and footnotes
  are nodes and no longer text. `Concept.warnings` lists the values that do not have the defined shape.
  `OkfPath.resolve` and `Bundle.resolve` resolve a path field such as `superseded_by`. `Concept.lineOf` gives the line
  of a span. These changes are source-incompatible:
  - `Bundle.okfVersion` moves to `Bundle.metadata.okfVersion`, and is now a `Maybe[String]`.
  - `Bundle.index` is now a `Maybe[Concept]`.
  - `Bundle.concepts` holds only files with a non-empty `type`. The other `.md` files are in `Bundle.skipped`, files that
    do not end in `.md` are in `Bundle.assets`, and unreadable documents are in `Bundle.invalid`. A path with a segment
    that starts with `.` is left out.
  - `OkfError.MissingBundleIndex` is removed. Check `Bundle.index` instead.
  - `OkfError.InvalidFrontmatter` has two more fields, the `path` of the document and the `line` of the problem.
  - `Bundle` has a new last field, `profileFailures`, with a default. `Bundle.load` fills it, and `Bundle.parse` does not
    change. A pattern match on `Bundle(...)` needs one more pattern, and compiled callers of the constructor must be
    recompiled.
  - `DocKind.of(path)` is replaced by `DocKind.classify(path, frontmatter)`, and `DocKind` has a new case, `Skipped`.
  - `Frontmatter.status` is a `Maybe[Status]`, and `Frontmatter.staleAfter` is a `Maybe[StaleAfter]`. `Status.raw` gives
    the text. `Concept.effectiveStatus`, `isCurrent` and `isStale(now)` apply the rules for absent and malformed values.
  - `Frontmatter` has new fields between the old ones, so construct it with named arguments. It no longer derives
    `Schema`; use `Frontmatter.parse`.

### Fixed
- The Markdown parser in `morphir-langkit-markdown` no longer throws on a heading behind a tab in a block quote or a
  list item, or on a link destination that ends at a backslash at the end of the text.
- `kb check` in the kb skill runs its checks again. It exited with 0 and checked nothing.

## [0.5.0-M13] - 2026-10-31

### Removed
- The classic ZIO-based library family, deprecated in 0.5.0-M12, is no longer published. Released versions stay on
  Maven Central. These artifacts stop at 0.5.0-M12 on the JVM and Scala.js:
  - `morphir`: use `morphir-model`, `morphir-naming` and `morphir-model-compat-v3`.
  - `morphir-interop-zio-json`: use `morphir-model` for v4 JSON and `morphir-model-compat-v3` for v3
    `morphir-ir.json`.
  - `morphir-interop-borer`: use the datamodel and Kyo Schema codecs in `morphir-model`.
  - `morphir-model-lowering`: use `V3Reader` in `morphir-model-compat-v3`.
  - `morphir-runtime-classic`: no replacement. Scala evaluation of Morphir IR ends with this release.
  - `morphir-tools`: use `kyo-system`, the `mill-morphir-elm` plugin or the Morphir CLI.
  - `morphir-tests`: no replacement.
- No published morphir library depends on ZIO now.

### Changed
- The `mck-ir` job runs the Morphir Compatibility Kit of Morphir CLI `0.4.0-beta.11`, which holds the shared
  `@version:3` reading cases from finos/morphir#1116.

## [0.5.0-M12] - 2026-10-31

### Added
- `morphir-model-compat-v3` reads v3 `morphir-ir.json`, the format morphir-elm writes, straight into the code model
  with `V3Reader`, without the classic library or ZIO. It reads `formatVersion` 3 and release strings in
  `[3.0.0,3.2.0)`, including v3.1 `Specs` documents; errors are typed values with a JSON path and the diagnostic code
  finos/morphir's format-version specification or Compatibility Kit assigns. `V3WireProjection` also writes `Specs`,
  `DerivedTypeSpecification` and module documentation, and has a per-node API (`V3WireProjection.Nodes`). The module
  now also publishes for Scala.js.
- The v3 reader is checked against finos/morphir's Morphir Compatibility Kit in a new `mck-ir` CI job, through an
  unpublished adapter module; `mise run mck:run` runs it locally.

### Changed
- `ModuleDefinition` and `ModuleSpecification` in `morphir-model` have an optional `doc`. Code that constructs them
  compiles unchanged, but the change is binary-incompatible. Their v4 JSON gains an optional `doc` member; documents
  written before still decode.

### Deprecated
- The classic ZIO-based library family is deprecated and will stop being published in a later milestone. Each
  artifact, on the JVM and Scala.js, and what replaces it:
  - `morphir`: `morphir-model` (code model and datamodel), `morphir-naming` and `morphir-model-compat-v3`.
  - `morphir-interop-zio-json`: `morphir-model` for v4 JSON; `morphir-model-compat-v3` for v3 `morphir-ir.json`.
  - `morphir-interop-borer`: the datamodel and Kyo Schema codecs in `morphir-model`.
  - `morphir-model-lowering`: `V3Reader` in `morphir-model-compat-v3`.
  - `morphir-runtime-classic`: no replacement yet. Scala evaluation of Morphir IR ends with the classic family.
  - `morphir-tools`: `kyo-system` for files and processes; the `mill-morphir-elm` plugin or the Morphir CLI to run
    morphir-elm.
  - `morphir-tests`: no replacement.

### Fixed
- The release upload checks every publishable POM before it sends one to Maven Central. In 0.5.0-M11 the check ran
  on pull requests and in `ci.publish`, but not in `ci.sonatype.libraries` and `ci.sonatype.plugins`, which the
  release workflow uses.
- Published POMs describe each artifact by name ("The morphir-naming package"). Until now every description read
  "The <module>.artifactName package", because the description interpolated the task rather than its value.
- `morphir-knowledge-logic` no longer depends on the classic `morphir` library, which put ZIO on its classpath.

## [0.5.0-M11] - 2026-10-30

### Added
- Shared OpenSpec html-design extension, core agent skills, locked templates, Mill-backed development tasks and CI validation.

### Changed
- Kyo moves to `1.0.0-RC7` and Scala to `3.9.0`, the version Kyo RC7 is built with. Consumers of the libraries need
  Scala `3.9.0` or later. The Mill plugins still compile with Mill's own Scala, `3.8.4`.
- The `morphir` library jars publish their scaladoc again. Scala `3.9.0` fixes the JDK 25 scaladoc crash that made
  them publish an empty doc jar.

### Fixed
- Scala.js and Scala Native artifacts of `morphir-connector-github`, `morphir-ui`, `morphir-langkit-markdown-kyo-ui`
  and `morphir-knowledge-okf` reach Maven Central. From 0.5.0-M05 to 0.5.0-M10 their POMs named versionless Kyo
  dependencies as JVM artifacts with no version, and Central did not accept them although the upload reported
  success. CI now checks every publishable POM on pull requests and when it builds publish artifacts.

## [0.5.0-M10] - 2026-09-24

### Added
- `morphir-scala-elm` answers `morphir.extension.describe` before or after initialization with its capability claims.
  A host can read the claims and exit without starting a session.
- Releases include a version-2 bundle descriptor, `morphir-scala-elm-<version>.bundle.release.json`, alongside the
  existing executables and checksums. Before `morphir extension repository publish --bundle`, put exactly these
  files in the bundle directory: the descriptor renamed to `release.json`, all five executables, and their five
  `.sha256` files. Leave `checksums.txt` out. This requires Morphir CLI `0.4.0-beta.7` or later.

### Changed
- MEP lifecycle refusals before initialization or after shutdown use `-32014`; malformed requests still use `-32600`.

## [0.5.0-M09] - 2026-09-23

### Changed
- `morphir-scala-elm` accepts the `sources` compile envelope as well as legacy `documents`. Requests carrying both
  envelopes are refused as invalid parameters.
- The MicroKanren library moved from `morphir-contrib-knowledge` to `morphir-knowledge-logic` on JVM and Scala.js.
  Its public Scala package remains `morphir.knowledge.logic`; consumers need to update the dependency coordinate.

### Removed
- The Scala Morphir CLI, including `server`, the version-only `morphir-intelligence` executable,
  legacy launchers, installers, and native/JVM CLI release packages. Use the Rust CLI from
  [finos/morphir](https://github.com/finos/morphir). The `morphir-scala-elm` MEP executable remains
  the process extension interface, with its existing release asset names and checksums. Reusable
  tooling, web/UI libraries, and the intelligence SDK remain available.

## [0.5.0-M08] - 2026-09-23

### Changed
- `morphir-scala-elm` workspace discovery accepts an explicit package name in Elm or Morphir spelling and reports its
  normal form as the project name: the name splits into segments on `/` and `.`, each segment splits into words as
  morphir-elm `Name.fromString` does, and the words join with `-`. `My.Package`, `My/Package` and `my/package` all
  report `my/package`. A name that has no segments, or a segment that has no letters or digits, is refused with
  `workspace.project-name.invalid`. This is the contract of finos/morphir#917, which the other Elm providers follow.

## [0.5.0-M07] - 2026-09-23

### Added
- `morphir-scala-elm` serves workspace discovery, so `morphir compile --input Example.elm --extension
  morphir-scala-elm` works with the one compile route of the `morphir` CLI. It declares the `workspace` capability with
  protocol `0.1.0-draft.1` and answers `morphir.workspace.discover` for a selection of Elm files with the same project
  name, exposed modules and failure codes as the other Elm providers. An extension index record for this release must
  list the `workspace` capability, because the host refuses a session whose capabilities differ from the record
  (#1070).

## [0.5.0-M06] - 2026-09-19

### Added
- The Elm MEP frontend executable `morphir-scala-elm` on the GitHub release: a GraalVM Native Image
  for macOS ARM64 and x64, Linux ARM64 and x64, and Windows x64, each with a `.sha256` sidecar, staged
  and verified with the CLI packages. It is a Morphir Extension Protocol 0.1 process that compiles the
  supported single-file Elm subset to Morphir IR v3, and it reports the release version as its
  provider version. The `morphir` CLI from finos/morphir runs it as the `morphir-scala-elm` extension
  (#1043).

### Changed
- CI and release promotion run on Java 26 (Temurin `26.0.2+10`), and the test matrices moved from
  Java 25 to Java 26 with them (#1060). The native CLI and MEP executables still build with GraalVM
  Community 25, because GraalVM Community has no JDK 26 release.

### Removed
- The Morphir desktop application (the Electron shell hosting morphir-ui) and its `appkit-electron`
  secret-storage integration. The Morphir desktop/web UI now lives at
  [finos/morphir-ui](https://github.com/finos/morphir-ui). `morphir-ui` remains in this repository
  as the shared library behind the local web host (`morphir server`), and `morphir-scala` continues
  as the Scala implementation and capability provider (markdown tooling, the GitHub connector).

## [0.5.0-M05] - 2026-08-27

The first release cut through the independent version streams, and the first since this changelog
existed. It carries roughly seventy merged pull requests; the notable ones are below, and the GitHub
release notes hold the full list, generated from the pull requests themselves.

### Added
- Native CLI packages on the GitHub release: GraalVM Native Image archives for macOS ARM64 and x64,
  Linux ARM64 and x64, and Windows x64, plus an executable JVM assembly as the portable package and
  the Windows ARM64 path. Every asset carries a `.sha256` sidecar and is verified again after upload
  (#1038).
- The Morphir desktop application: an Electron shell hosting morphir-ui, with Scala.js in both
  processes over a kyo-jsonrpc seam. It is packaged for macOS, Linux and Windows and published to a
  GitHub Release and to Maven Central, each asset carrying a `.sha256` sidecar (#986, #987, #988).
- A knowledge base under `kb/`, with the kb tooling, Decision Records as a third register, and an
  intent lifecycle that CI checks (#936, #939, #942, #948).
- Buildkit core: a Morphir-agnostic typed task graph with the outcome executor, alongside
  morphir-prelude (#966, #971).
- A GitHub connector, and the published library families (#983).
- The Mill Morphir plugins, dogfooded by this repository (#955).
- Mirrored Morphir IR sources, validated against the schemas (#945).
- Independent version streams: the libraries, the Mill plugins and the desktop application each take
  their version from their own changelog and tag stream (#991).
- A Kyo runtime data foundation, moving to kyo 1.0.0-RC6 (#950).
- Elm port and effect module metadata, carried through lowering (#937).

### Changed
- The local browser host command is now `morphir server`; the earlier `morphir serve` spelling is
  removed (#1036).
- Releases run in two phases: pushing a release tag stages a draft GitHub release with verified
  assets, and publishing that draft is what promotes the release to Maven Central (#1038).
- The repository moved to trunk-based development. Pull requests target `main` and merge into it;
  the `develop` integration branch, its promotion pull request and its back-migration are retired.
  Snapshots publish from `main` alone, and `squire branch refresh` now requires `--target`. See
  decision 0014.
- Snapshot coordinates now count toward the release the changelog names next, rather than away from
  the last one that shipped. `0.5.0-M05-12-SNAPSHOT` means twelve commits into work that will become
  `0.5.0-M05` (#991).
- Squire's tooling is Scala rather than Python (#956).
- Durable task tracking moved to beads (#941).

### Removed
- `Concept.splitFrontmatter` and its `closingFence` helper are gone from the public API of
  `morphir-knowledge-okf` on JVM, JS and Native, with no deprecation shim. Where a frontmatter fence
  ends is a syntax question the Markdown parser now answers: parse with a frontmatter-enabled profile
  (`MdProfile.commonmark.withYamlFrontmatter`) and read `Root.frontmatter` (#1025).

### Fixed
- Closure parameter patterns are retained in the model (#952).
- Sonatype publishing is serialized, so it no longer crashes in SubstituteLogger (#958).
- A breaking-change label no longer drafts a 1.0.0 release (#951).

## [0.5.0-M04] - 2026-04-22

### Added
- Released before this changelog existed; see the GitHub releases for detail.
