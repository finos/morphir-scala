# Proposal

## Why

The repository has two OKF checkers. `morphir.knowledge.okf` ships a validation engine, and `kb check` in
`.claude/skills/kb` has its own copy of the same rules, with its own YAML and Markdown parsers. The two already
disagree. A `log.md` with the heading `## Last week`, or a footnote that names no source, breaks an OKF rule that the
library reports, and `kb check` says nothing. Each OKF revision must also be applied twice.

A trial run of the engine over the real `kb/` (224 documents, 0.8 s) showed that the port is practical. Most
differences from `kb check` came from two things that the engine does not know yet: files outside the bundles, and
documents that are mirrored from another repository.

The operations of `kb` are also useful to other hosts: the Rust CLI in `finos/morphir`, a desktop, or an agent process.
Today they are inside one command-line tool, with its output format and its access to the disk.

## What Changes

**Library (`morphir-knowledge-okf`)**

- A `Knowledge` can name other files and directories of its store, so a link from a bundle to `AGENTS.md` is not broken.
- A concept gives the text of any frontmatter key as written, so a rule in a profile can read `created` or `supersedes`.
- A new advisory rule, `frontmatter-duplicate-key`, reports a key that is there twice. The library keeps the last value,
  so today nobody hears about the first.
- A `Knowledge` gives the store path of a document, and a `RulePlan` gives its profiles, so a host can load and show the same
  documents that the validation reads.
- A `Register` gives a typed view of the concepts of one type: record ids, states, duplicate ids and supersession. It is
  the read side of mission-control's registers. A successor can be a path, as OKF says, or a record id.
- A record id can have a prefix for its area, such as `UI-0002`. A bundle registers its prefixes in its root index.

**Hosting library (`morphir-knowledge-hosting`, new)**

- A new published module, `morphir/knowledge/hosting`, has the operations on a knowledge base that a host needs. This change
  adds the checks.
- A host supplies what the checks need as Kyo capabilities: a reader for the files, and a history for pinned sources. The
  module has a reader for memory, a reader for disk that does not follow symbolic links out of the store, and a history for
  git checkouts.
- The rules for decision records and for intents are an optional profile in this module, so every host can use them.

**`kb` tool**

- **The Scala sources move** from `.claude/skills/kb` to `tools/kb`, a module of the main build that depends on the
  hosting library. The launcher stays at `.claude/skills/kb/kb`, with the same commands and options.
- `kb check` and `kb intent check` run the checks of the hosting library, and the tool keeps only its options, its output
  and the house rules of this repository (figure captions, `README.md` in a bundle), as a profile.
- `kb check` now also reports the library's other rules, such as `log-undated-section`, `citation-unresolved` and
  `source-incomplete`. The repository has no such findings today.
- The checks accept a decision or an intent with a prefixed id when the root index of its bundle registers the prefix in
  `record_prefixes`. Records with only a number stay valid, and no file is renamed.
- `kb intent check` warns about two intents with one id. Today `0035` and `0036` each name two intents.
- The rule names, the JSON fields, the exit codes and the options stay. Some messages and lines change, because they
  come from the library. `duplicate-title` reports each concept after the first one, and not every one of them.
- `kb intent check` checks every bundle with `intent: true`, and not only the first one.
- `kb refresh markdown` repairs what the new check reports: it accepts relative entries, and a link in a sentence is no
  longer an entry.
- **BREAKING (tool)** A relative path in `--out`, `--refs`, `--kb` or `--db` starts at the repository root. It started
  at the skill directory.

**Not in this change**

- The other commands (`index`, `sync`, `refresh`, `show`, `search` and the `intent` verbs) keep their own loader. A
  follow-up issue moves them and removes SnakeYAML and commonmark-java.
- The first use of prefixes. This change registers none, because the commands that keep the old loader do not find a
  prefixed record. A change after this one teaches them, adds a verified command that gives chosen records a new id, and registers
  the first prefixes.
- mission-control's transitions with obligations, typed reference fields and templates.
- A process that exposes the operations to a host outside Scala, over JSON-RPC. It comes with its first consumer.
- Writing. The capability for it and the edits of records come with the change for prefixed ids.
- YAML rule packs for this repository's knowledge base.

## Capabilities

### New Capabilities

- `knowledge-hosting`: how a host checks a knowledge base through capabilities that it supplies.
- `okf-registers`: how OKF concepts of one type are read as records, with ids, registered prefixes, states and
  supersession.

### Modified Capabilities

- `okf-consumption`: a concept gives the text of any frontmatter key as written.
- `okf-traversal`: a set of bundles can know other paths of its store, and links to them are not broken. It also gives the
  store path of a document.
- `okf-validation`: the advisory document rules get `frontmatter-duplicate-key`, and a rule plan gives its profiles.
- `knowledge-base-conformance`: the kb checks run on the library's rules, with the repository's severities, its leniency
  for mirrored documents, registered id prefixes and a fixed report format.

## Tracking

Beads issue `morphir-pmr`. It depends on `morphir-vve`, which is closed. `morphir-efm` (stop accepting record ids in
`superseded_by`) comes after this change and gets smaller by it.

## Pull requests

Three pull requests, in this order: the OKF library, the hosting library, and the tool. Each one is green without the next.

## Impact

- Code: `morphir/knowledge/okf` and the new `morphir/knowledge/hosting` on JVM, JS and Native, and `.claude/skills/kb/*.scala`, which moves to `tools/kb`.
- Build: a new published module, `morphir.knowledge.hosting`, and a new unpublished one, `tools.kb.jvm`. The skill's copies of `mill`, `mill.bat` and `.mill-version` go away.
- CI: the `knowledge-base` job compiles the build and the library before it checks. In exchange, it tests the library
  against a real knowledge base.
- Compatibility: the library changes are additive in source and in binary form. A document with a duplicate key gets
  one more warning. A broken library or build also stops `kb`, because both are
  in one build now.
- Documentation: a decision record supersedes decision 0002, whose reason was a limit of Mill scripts, and another one
  records the hosting library. The skill guide,
  the references, `kb/AGENTS.md`, two capability documents and the library README change too.
