---
type: Capability
title: Knowledge Base Tooling
description: "The kb skill manages the OKF knowledge base and the intent recorded in it, from the command line."
tags: [tooling, kb]
status: stable
---

# Knowledge Base Tooling

morphir-scala carries its own knowledge base under `kb/`, and a command-line tool that maintains it. The sources are the
module `tools.kb` of the main build, and the launcher is `.claude/skills/kb/kb`. Mill compiles the tool on the first run,
so there is no install step.

```bash
.claude/skills/kb/kb list
```

## What it does

| Area | Commands |
| ---- | -------- |
| Navigation | `list`, `show`, `search` |
| Correctness | `check`: OKF v0.3 conformance, staleness, and provenance drift against `.refs/` |
| Indexing | `index`, `query --sql`, `search --index` |
| Authoring | `new-bundle`, `add-concept` |
| Reconciliation | `refresh`, narrowed by `refresh markdown` or `refresh db` |
| Intent | `intent new`, `intent list`, `intent show`, the transition verbs, `intent check` |
| Decisions | `decision list`, `decision show` |
| Records of both | `record rekey`: a new id for a decision or an intent |

Every command accepts `--json`, and Mill's progress output goes to stderr, so JSON on stdout pipes cleanly into `jq`.

## How it is built

The check commands and `record rekey` use two libraries of this repository. `morphir-knowledge-okf` reads the bundles and has
the rules of the Open Knowledge Format. `morphir-knowledge-hosting` reads the files, finds the bundles, has the rules for
decision records and intents, and plans and writes a new id. The tool adds its options, its output, and the house rules of this repository.
[Decision 0020](/decisions/0020-hosts-share-one-knowledge-hosting-library.md) has the reason for the split.

The other commands still have a loader of their own, with commonmark-java for Markdown and SnakeYAML for frontmatter. They
use the registers of the library for the ids. kyo
is the standard library: `kyo.Path` for files, `kyo.Command` for subprocesses, and kyo-case-app for the command line.

## What it maintains

- **Bundles** under `kb/bundles/`, following the [Open Knowledge Format](https://github.com/open-knowledge-format/open-knowledge-format/blob/main/SPEC.md) v0.3.
- **A SQLite index** at `.dev/kb/index.db` — derived state, gitignored, rebuilt from the markdown. It carries
  full-text search, the link graph in both directions, headings, provenance, and a generic frontmatter table that
  lets other tooling query its own facets without changing the schema.
- **Intent** — work this project means to do, is doing, or has done, with a lifecycle whose obligations are enforced
  rather than merely documented.

## What keeps it honest

`kb check` is a linter for authors, so it is stricter than an OKF consumer. It reports a `README.md` or an untyped
`.md` file inside a bundle as an error, although OKF consumers skip such files, and its messages say that the rule is
repository policy. It reads `stale_after` as an instant, and `--now` or `--date` fixes the instant it compares with. A
mirrored document is held to a short list of rules only, because nobody here can correct it.

`kb check` validates decision records, and `kb intent check` validates the intents of every bundle with `intent: true`.
Both require `superseded_by` to be the path of a record in the same register, with `status: deprecated`. Both accept a
bare record id for one release, with a warning.

Every command reads the id of a record in the same way: a number, or a prefix that the root index of the bundle registers and
a number, such as `UI-0002`. An id that two records share is an error that lists both. `kb record rekey` gives one record a new
id. It first shows each line that would change. With `--write`, it changes the files only when every reference keeps its target
and neither check would report more, and then compares again. A record keeps its old ids, so `kb intent show` still finds it by
the id in an old commit message.

`kb check` re-reads the markdown and is always current; the index is a snapshot and can be stale. `kb refresh`
reconciles both kinds of derived state — rewriting index bullets that have drifted from their concept's
`description`, and rebuilding the database when files have changed.

The generated intent index is the clearest case: nobody hand-maintains it, so it cannot rot.

## Related

Intent lives in the `intent` bundle. Its lifecycle, and the reasoning behind keeping intent and capability as
separate documents, are recorded in `kb/CONTEXT.md` and in decisions 0001 and 0003.
