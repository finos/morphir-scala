# Proposal

## Why

The Open Knowledge Format released v0.3 on 2026-10-23, in a new home: `open-knowledge-format/open-knowledge-format`.
Our OKF support still targets v0.2, and the spec URL we link to is in a repository that is now marked deprecated. Some
v0.3 consumer rules contradict what we do today. Because of that, `morphir.knowledge.okf` rejects bundles that v0.3
calls conformant. For example, `Bundle.parse` fails a bundle that has no `index.md` or no `okf_version`, and
`Concept.parse` fails a document whose `tags` is one scalar instead of a list. Our own knowledge base also writes a
v0.3-defined key, `superseded_by`, with a meaning that v0.3 does not give it.

v0.3 §4.2 also names the body dialect: CommonMark, with GFM tables and footnotes in the `[^label]` form. §5.1 uses
such a footnote to attribute a claim to a `sources` entry. `Concept.parse` reads bodies as plain CommonMark, so a table
is a paragraph of pipes. `morphir-langkit-markdown` has no footnote support at all: `[^1]` is literal text, and
`[^1]: text` is not a definition.

## What Changes

**`morphir.knowledge.okf` library: becomes a v0.3 consumer**

- **BREAKING** `Bundle.parse` no longer fails when `index.md` or `okf_version` is absent. `Bundle.okfVersion` and
  `Bundle.index` become `Maybe`, and `OkfError.MissingBundleIndex` is removed.
- **BREAKING** Concept discovery follows v0.3 §3.2. A `.md` file is a concept only when it is not reserved and its
  frontmatter has a non-empty `type`. Other `.md` files are skipped. Files and directories that start with `.` are not
  part of the bundle. Files that are not `.md` are assets. `Bundle` reports skipped documents and assets; it does not
  drop them silently.
- A document whose frontmatter is not a YAML mapping no longer fails the whole bundle. `Bundle` keeps it as an
  invalid document with its error, and reads the others, so a validator can report it next to everything else.
- Path fields resolve to a typed result (in the bundle, root fallback for v0.2 bundles per §12.1, escaping, or
  external), so callers can tell how a value resolved.
- Frontmatter decoding follows the v0.3 consumer rules (§11.2). An unknown key, at any level, is never an error. A
  null, an empty string and an empty list read as absent. One item where a list is expected reads as a list with one
  item. A value outside its vocabulary is kept.
- New typed fields: `superseded_by` (§5.4), and bundle metadata `license` on the root index (§8.1). Unknown keys,
  including `x-*` extension keys, stay available through the raw frontmatter text and a generic value view.
- `stale_after` is read as an instant. A date-only value is the start of that day in UTC. A value that does not parse
  is kept as malformed and is never fresh (§5.5).
- Concept bodies are parsed in the OKF dialect: CommonMark, GFM tables and footnotes, and YAML frontmatter.
- A concept lists its citations (§5.1): each footnote reference with its label, its line, and the `sources` entry
  whose `id` equals the label exactly, when one exists.

**`morphir-langkit-markdown`: footnotes**

- Add `MdExtension.Footnotes` (tag `footnotes`). It is opt-in. `MdProfile.gfm` stays the five extensions that the GFM
  specification defines, so a GitHub-like profile is `MdProfile.gfm.withExtension(MdExtension.Footnotes)`.
- Parse footnote definitions (`[^label]: …`, a container block) and footnote references (`[^label]`, only when a
  definition matches) into the CST and the AST. The CST round-trips the source exactly.
- Render footnotes in the Markdown writer, the ScalaTags writer (as cmark-gfm does) and the kyo-ui writer. Expose
  the new node kinds to the `trees` query module.
- Measure against the footnote examples of cmark-gfm's `test/extensions.txt`, vendored byte-identical, with a
  recorded conformance baseline.
- **BREAKING (source)** `Compiler[Out]` gains abstract methods for footnotes, so a `Compiler` written outside this
  repository must implement them. `MdNode.FlowContent` and `MdNode.PhrasingContent` gain members, so an exhaustive
  match over them needs new cases.

**`kb` skill (checker and scaffolder): checks and writes v0.3**

- `kb new-bundle` and `kb intent init` declare `okf_version: "0.3"`.
- The OKF known-key list becomes the v0.3 list (adds `superseded_by`, `usage_window` and `license`). Messages name
  v0.3.
- `stale_after` is parsed from the scalar as written, as an instant (date-only is accepted), and compared with an
  injectable `now` (`--now`). A malformed value is a warning, not a silent pass. Register dates keep working.
- `log.md` with frontmatter is an error (§9).
- The `readme-in-bundle` and `concept-no-frontmatter` errors stay, because they are producer policy for this
  repository. Their messages change: such a file is "skipped by OKF consumers", not "parsed as a concept".

**Knowledge base: declares v0.3**

- All bundle-root `index.md` files declare `okf_version: "0.3"`.
- `kb/AGENTS.md` and `kb/README.md` link to the v0.3 spec in its new repository, and their summaries match v0.3.
- **BREAKING (register data)** In intent and decision records, `superseded_by` holds a bundle path (for example
  `/0043-retire-morphir-toolkit.md`), not a record id. A superseded record also sets `status: deprecated`, so OKF
  consumers read the edge. For one release, the `kb` tooling still accepts a bare id with a warning that names the
  path to write. The four intent records that use `superseded_by` today are migrated.
- A `kind: feature` intent records footnote support. Intent 0035 no longer lists footnotes as unresolved.

## Capabilities

### New Capabilities

- `okf-consumption`: how the `morphir.knowledge.okf` library reads an OKF bundle: which files are concepts, how
  frontmatter values are interpreted, how bodies are parsed, which inputs are tolerated and which are reported.
- `markdown-footnotes`: how `morphir-langkit-markdown` recognizes, represents, round-trips and renders footnote
  definitions and references when the footnotes extension is enabled.
- `knowledge-base-conformance`: what the `kb` tooling writes and enforces for bundles under `kb/`: declared OKF
  version, OKF and producer keys, lifecycle fields and the `superseded_by` form of the intent and decision registers.

### Modified Capabilities

None. No existing spec covers OKF or the knowledge base.

## Tracking

Beads issue `morphir-kvu`.

## Impact

- Code: `morphir/knowledge/okf` (all platforms: JVM, JS, Native, and Wasm if present), with its tests.
  `GithubIngest` builds `Concept` values and must compile against the new shapes. No other module depends on the
  library.
- Code: `morphir/langkit/markdown` (parser, CST, AST, `Compiler`, fold, Markdown writer) and its `scalatags`,
  `kyo/ui` and `trees` modules, on every platform each one builds for. `testing.mill` derives the new fixture.
- Vendored data: `cmark-gfm` `test/extensions.txt` at commit `63dd7b72e0b785a967cb2f760e22e4e5e45bcd4b`, under
  `morphir/langkit/markdown/scalatags/test/specs/`.
- Tooling: `.claude/skills/kb` (`KbModel`, `KbCheck`, `KbIntent`, `KbDecision`, `KbScaffold`, `kb.scala`, `KbTests`,
  `SKILL.md`, references).
- Data and docs: 8 bundle-root `index.md` files, 4 intent records, intent 0035, a new intent, `kb/AGENTS.md`,
  `kb/README.md`.
- Published API: `morphir-knowledge-okf` has source-incompatible changes (`Bundle` fields, `OkfError` case removed).
  `morphir-langkit-markdown` has source-incompatible changes (`Compiler` methods, widened content unions). Both need
  CHANGELOG entries.
- Dependencies: none new. The library already uses `kyo-schema-yaml`.
