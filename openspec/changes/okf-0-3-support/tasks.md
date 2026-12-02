# Tasks

Tracking: beads `morphir-kvu`. Design references (`MD-1`, `OKF-1`, `KB-2`, `REG-1`, …) point to
[design.html](design.html). Group 1 (footnotes) and groups 2 and 3 (OKF library) can run in parallel until task 3.3,
which needs group 1. Groups 4 and 5 (kb tooling and knowledge-base data) land as one slice: tasks 4.3, 5.1 and 5.2
go in one commit, because the new supersession checker fails `kb check` until the records are migrated.

Commands:

- markdown: `./mill morphir.langkit.markdown.__.test`
- OKF library: `./mill morphir.knowledge.okf.{jvm,js,native}.test`
- kb: `mise run kb:test` and `mise run kb:check`

## 1. langkit-markdown: footnotes (MD-1, MD-2, MD-3, MD-4)

- [ ] 1.1 Before any parser change, record a JMH baseline:
  `./mill morphir.benchmarks.jvm.runJmh -f 1 -wi 3 -i 3 -w 1s -r 1s 'MarkdownParseBenchmark.*'`.
  Verify that the output is saved under `.dev/.sdlc/okf-0-3-support/out/`.
- [ ] 1.2 Add `MdExtension.Footnotes` (`specTag` `footnotes`), and make `MdExtension.gfm` an explicit set of the five
  specified extensions. Add `MdNode.FootnoteDefinition` and `MdNode.FootnoteReference` to `FlowContent` and
  `PhrasingContent`, with `children`, `text` and `unpositioned` cases. Add the matching `MdCstNode` kinds and the `dsl`
  combinators. Verify that `MdProfile.gfm.extensions` still has exactly five members, and that
  `./mill morphir.langkit.markdown.__.compile` succeeds on every platform.
- [ ] 1.3 Block parse (MD-1): recognize `[^label]:` definitions as container blocks in `Parser` and `CstParser`, before
  link reference definitions, only when the profile enables footnotes. Verify with tests for every scenario under
  "Recognize footnote definitions" and "Footnotes are an opt-in extension". The extension-off test pins `[^a]: /x` to
  today's parse.
- [ ] 1.4 Inline parse (MD-1): on both AST paths (`Parser` and `Lower`), collect a map from each normalized footnote
  label to the definition's label. In `InlineParser`, resolve `[^label]` against it in cmark-gfm's bracket order:
  inline link, then full or collapsed reference link, then footnote, then shortcut reference. Store the label as
  written and the definition's label on the node. An unmatched label falls through to the existing bracket handling.
  Verify with tests for every scenario under "Resolve footnote references" and "Links take precedence over footnote
  references", plus a reference inside link text and a definition inside a list item and a block quote. Verify that the `Parser`-versus-`Lower` agreement tests pass on
  footnote inputs.
- [ ] 1.5 Round trip: extend `Cst.print` and the tiling check, and write definitions and references in `MdWriter`.
  Verify with tests for both scenarios under "Round-trip footnote source", over every footnote input in the suite.
- [ ] 1.6 Fold and algebra (MD-3): add `footnoteReference`, `footnoteItem` and `footnotes` to `Compiler`, and the
  numbering pre-pass to `MarkdownFold`, keyed by the definition's label. Implement them in `ScalatagsCompiler` with
  cmark-gfm's exact attributes, and in `KyoUiCompiler`. Verify with tests for every scenario under "Render footnotes as cmark-gfm does" and "Render
  footnotes in the kyo-ui writer".
- [ ] 1.7 Expose both node kinds in `trees` (`MdNodeQueryableTree`, `CstQueryableTree`). Verify with the "Query by kind"
  scenario in `MarkdownTreesTests`.
- [ ] 1.8 Conformance (MD-4): vendor cmark-gfm `test/extensions.txt` at commit
  `63dd7b72e0b785a967cb2f760e22e4e5e45bcd4b` as `cmark-gfm-extensions.txt`, byte-identical, and add its row to
  `specs/README.md`. Derive `cmark-gfm-footnotes.json` in `markdownConformanceFixtures`. Add the
  `cmark-gfm footnotes` entry to `conformance-baselines.json` and to `ConformanceTests.profileOf`. Verify that the
  vendored file's SHA-256 matches the upstream file, and that the suite reports 3 of 3 with the CommonMark and GFM
  baselines unchanged.
- [ ] 1.9 Run the JMH benchmarks again and compare them with task 1.1. Verify that the benchmarks for constructs without
  footnotes stay within run-to-run noise, and record the comparison in the pull request description.
- [ ] 1.10 Document footnotes in the module `README.md` (how to enable them, and the GFM-profile note), and add a
  `CHANGELOG.md` entry. The entry has an `### Added` item for footnotes and a `### Changed` item for the new `Compiler`
  methods and the widened content unions. Verify with `./mill --ticker false -i ci.lint` and a read of both.

## 2. OKF library: lenient frontmatter decoding (OKF-1, OKF-3, OKF-4)

- [ ] 2.1 Spike: decode a frontmatter string to `kyo.Structure.Value` and decode that value to a derived case class,
  on JVM, JS and Native. Verify with a throwaway test on all three platforms. Record in `design.html` OKF-1 whether
  stage 2 uses the derived schema or the hand-written fallback.
- [ ] 2.2 Add two-stage decoding to `Frontmatter.parse`:
  - reject a frontmatter block that is not a mapping
  - apply the §11.2 normalization: null, empty and empty list read as absent; a lone item becomes a list for `tags`,
    `sources`, `verified` and `parameters`; a `sources` entry without `resource` is dropped with an `OkfWarning`
  - keep unmodelled top-level keys in `extensions`

  Verify with `ConceptTests` cases for every `okf-consumption` scenario under "Accept unknown keys", "Read absent,
  empty and single-item values", "Ignore family entries" and "Report frontmatter that is not a YAML mapping".
- [ ] 2.3 Add:
  - `Status` (with `Other(raw)`) and `StaleAfter` (`At` / `Malformed`, using `kyo.Instant`; date-only means UTC
    midnight)
  - `superseded_by`
  - `Concept.effectiveStatus` and `Concept.isStale(now)`
  - the raw `YamlDocText` on `Concept`
  - `PathResolution` and `OkfPath.resolve(from, value, declared, exists)`, with the §12.1 root fallback

  Verify with tests for each scenario under "Keep values outside a vocabulary", "Read superseded_by as a path",
  "Report how a path field resolved" and "Read stale_after as an instant", on all three platforms.

## 3. OKF library: v0.3 bundle reading and body dialect (OKF-2, OKF-5)

- [ ] 3.1 Add `BundleMetadata` and `DocKind.Skipped`, and replace `DocKind.of` with
  `DocKind.classify(path, frontmatter)`. Change `Bundle.parse` so that it:
  - drops dot-paths
  - reports non-`.md` keys and `assetPaths` as assets
  - reports untyped `.md` files in `skipped`
  - keeps a document whose frontmatter is not a mapping, or whose Markdown does not parse, in `invalid` with its error,
    and reads the others
  - makes `index` a `Maybe`
  - no longer uses `OkfError.MissingBundleIndex`, which is removed

  Rewrite the two `BundleTests` failure cases as success cases. Verify with tests for every scenario under "Read a
  bundle without a root index", "Expose bundle metadata", "Classify concepts by type", "Never treat reserved files as
  concepts", "Exclude dot-paths and classify assets" and "One bad document in a bundle". Include the Purpose running
  example as one end-to-end test.
- [ ] 3.2 Update `GithubIngest` for the new `Concept` and `Frontmatter` shapes. Verify that `GithubIngestTests` pass and
  that `./mill morphir.knowledge.okf.__.compile` succeeds on every platform.
- [ ] 3.3 Add `Okf.markdownProfile` (needs group 1), make `Concept.parse` use it, and add `Citation`,
  `Concept.citations` and `Concept.citedSources`. Verify with tests for every scenario under "Parse concept bodies in
  the OKF dialect" and "Expose citations".
- [ ] 3.4 Add a `CHANGELOG.md` `### Changed` entry under the topmost undated heading. Give each source-incompatible
  change and its replacement:
  - `Bundle.okfVersion` moves to `Bundle.metadata.okfVersion`
  - `Bundle.index` becomes a `Maybe`
  - `OkfError.MissingBundleIndex` is removed
  - `DocKind.of` is replaced
  - `Frontmatter.status` and `staleAfter` are typed

  Update the scaladoc on `Bundle`, `Concept`, `Frontmatter`, `DocKind` and `Okf` to cite OKF v0.3 sections. Verify with
  `./mill --ticker false -i ci.lint` and a read of the entry.

## 4. kb tooling: v0.3 checks and scaffolding (KB-1, KB-2, KB-3, REG-1)

- [ ] 4.1 In `KbStore` and `KbModel`:
  - build SnakeYAML with no implicit timestamp tag, so timestamp scalars stay the strings as written, and remove the
    `java.util.Date` branch
  - move `superseded_by` into the OKF `Known` set, and add `license` and `usage_window`
  - treat `x-` keys as recognized
  - change the `frontmatter-unknown-key` message to name OKF v0.3

  Verify with `KbTests` cases:
  - the three "Recognize the v0.3 key set" scenarios, with `usage_window` added
  - "Keep register dates readable"
  - the existing `created: 2026-07-28` regression, unchanged
- [ ] 4.2 In `KbCheck` and `kb.scala`:
  - replace `parseDate` with `parseInstant` (date-only means UTC midnight; any other value must be RFC 3339 with an
    offset)
  - compare `now >= stale_after`, with `now` from `--now`, else `--date`, else the current instant, read once
  - add the `stale-after-malformed` warning and the `log-has-frontmatter` error
  - reword `readme-in-bundle` and `concept-no-frontmatter` as repository policy

  Verify with `KbTests` cases for every "Check stale_after" scenario (including the unquoted offset-free value and the
  exact boundary), "Reject frontmatter on log files" and "Keep README".
- [ ] 4.3 Add the shared `superseded_by` reader (path form, or a legacy id with a `superseded-by-id` warning). Use it in
  `KbIntent` and `KbDecision`, and add the `superseded-by-not-deprecated` error. Change `kb intent supersede` so it writes
  the path and `status: deprecated`. Commit this together with tasks 5.1 and 5.2. Verify with `KbTests` cases for every
  scenario under "Register superseded_by holds a bundle path" and "Accept register ids for one release", and verify
  that `mise run kb:check` passes on that commit.
- [ ] 4.4 Set `okf_version` `"0.3"` in both scaffolders: the `kb new-bundle` default (`kb.scala`) and `kb intent init`
  (`KbIntentEdit.scala`). Update the kb `SKILL.md` and `references/` for the new checks, the path form of
  `superseded_by`, `--now`, and v0.3. Verify both "Scaffold" scenarios with `KbTests` cases that run the commands, and
  verify that `mise run kb:test` passes.

## 5. Knowledge base: declare v0.3, migrate registers, record intent (REG-1)

- [ ] 5.1 In intents 0025, 0028, 0030 and 0031, rewrite `superseded_by` to the bundle path of the successor record and
  add `status: deprecated`. Verify that `mise run kb:check` reports no `superseded-by-id` or
  `superseded-by-not-deprecated` finding.
- [ ] 5.2 Set `okf_version: "0.3"` in the 8 bundle-root `index.md` files. Verify that
  `grep -rh '^okf_version' kb/bundles --include=index.md | sort -u` prints only `okf_version: "0.3"`, and that
  `mise run kb:check` passes.
- [ ] 5.3 Update `kb/AGENTS.md` and `kb/README.md`:
  - v0.3, with spec and overview links to `open-knowledge-format/open-knowledge-format`
  - the §3.2 rules (an untyped `.md` file is skipped; dot-paths; assets)
  - bundle metadata `title`, `description` and `license`
  - `superseded_by` with `status: deprecated`
  - `stale_after` as an instant
  - the §4.2 body dialect, with footnotes that cite `sources` ids

  Verify that `grep -rn "v0\.2" kb/*.md` shows no file that still names v0.2 as current, and that the "Guidance links"
  scenario holds.
- [ ] 5.4 With the `intent` skill, record a `kind: feature` intent for Markdown footnotes. It cites this change and the
  cmark-gfm source. Its state matches where the implementation is when the task runs. Remove footnotes from the
  *Unresolved* section of intent 0035, and point to the new intent. Verify that `mise run kb:check` passes and that
  `kb intent list` shows the new intent.
- [ ] 5.5 Record a follow-up that removes legacy-id acceptance from `superseded_by` after one release. First resolve
  the tracking mode with `.claude/skills/squire/squire tracking status --quiet`. If the mode is `beads`, open a beads
  issue linked to `morphir-kvu` and verify that `bd show` lists the dependency. Otherwise, write the follow-up into the
  pull request description and the handoff summary, and do not run `bd` write commands.

## 6. Integration

- [ ] 6.1 Run these and verify that all of them pass:
  - `mise run openspec:verify`
  - `mise run lint`
  - `mise run test:jvm`, `mise run test:js` and `mise run test:native`
  - `mise run kb:test` and `mise run kb:check`

## Workflow follow-up

- Follow AGENTS.md for review, the green-CI pull request, archive, closure of `morphir-kvu` and release approval.
- Archive the change after merge with `openspec-archive-change`.
