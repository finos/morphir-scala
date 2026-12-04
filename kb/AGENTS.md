# AI Agent Guidelines for the Morphir Knowledge Base (`kb/`)

See the root [AGENTS.md](../AGENTS.md) for project-wide guidelines. This file covers everything specific to `kb/` and
is the primary source of truth for authoring and consuming knowledge bundles here.

## What lives here

`kb/` is the knowledge base root. Bundles land under `kb/bundles/`, one directory per bundle. Nothing under `kb/` is
compiled, referenced by the Mill build, or shipped as part of a published artifact — it is documentation-as-data,
read by humans and agents.

Bundles conform to the **Open Knowledge Format (OKF)**, currently **v0.3**:

- Spec: <https://github.com/open-knowledge-format/open-knowledge-format/blob/main/SPEC.md>
- OKF overview: <https://github.com/open-knowledge-format/open-knowledge-format>

When this file and the spec disagree, the spec wins — and the disagreement is a bug in this file worth fixing.

## Bundle structure

```
kb/bundles/<bundle-slug>/
  index.md                 # Bundle root index; the only index with frontmatter (the bundle metadata)
  log.md                   # Optional update history
  <concept>.md             # Concept document at bundle root
  <subdirectory>/
    index.md               # Directory index (no frontmatter)
    <concept>.md
  sync.yaml                # Optional: what this bundle mirrors from an upstream repository
  sync.lock.yaml           # Generated companion to sync.yaml; never hand-edited
  sources/                 # The mirrored subtree, named by `root:` in sync.yaml
```

- `<bundle-slug>` is lower-case kebab-case, matching the slug convention used elsewhere in this repo.
- An `.md` file that is not `index.md` or `log.md`, and whose frontmatter has a non-empty `type`, is a
  **concept document**.
- An `.md` file without frontmatter, or without `type`, is not a concept. OKF consumers skip it, and the bundle stays
  conformant. Repository policy is stricter: `kb check` reports an authored file like that as an error, because here it
  is nearly always a concept that lost its frontmatter.
- A file whose name does not end in `.md` is an **asset**. A link, an image or a path field may point to it.
- OKF excludes files and directories whose names start with `.` from the bundle. `kb check` does not read them either,
  so nothing checks a `.md` file there. Do not put one there.
- `index.md` and `log.md` are reserved filenames outside a mirrored subtree. Do not use them for concepts.
- Subdirectories nest freely; depth is a modelling choice, not a spec constraint.

## Grouping directories

Related bundles may be grouped one level deeper — `kb/bundles/<group>/<bundle-slug>/`. Two rules keep a grouping
directory from being mistaken for a bundle:

- **A grouping directory gets a `README.md`, never an `index.md`.** An `index.md` is the marker of a bundle root; use
  it there and a consumer will try to walk the group as a bundle.
- **Never put a `README.md` *inside* a bundle.** OKF consumers skip a `README.md` that has no `type`, so they never read
  the orientation in it. OKF allows the file; repository policy does not, and `kb check` reports it as an error.
  Bundle-level orientation belongs in `index.md`.

A group's `README.md` should list its bundles and record any constraints shared across them (which upstream sources
are authoritative, which are off-limits). Bundles in the same grouping directory are **co-located**. A Glossary or
Data Dictionary in one of them is a valid term catalog for the others. See [Glossaries and data dictionaries](#glossaries-and-data-dictionaries).

## Mirrored bundles

A bundle may carry a `sync.yaml` naming an upstream repository and the paths it mirrors. Everything under the
subtree that manifest's `root:` names is upstream's material, vendored here so it can be read exactly, diffed, and
edited with the edits sent back. Use it when a paraphrase will not do; use `sources` (below) when it will.

- **Markdown in the mirror is a concept document**, but its frontmatter is upstream's. The knowledge base owns one
  fenced `# kb:begin` … `# kb:end` region inside it, holding the `type` OKF requires and the upstream path.
  `kb sync push` deletes exactly that region to recover upstream's bytes, so do not edit inside the fence by hand,
  and do not reformat anything outside it.
- **The fence is generated from `sync.yaml`.** `kb sync pull` rewrites it whenever the manifest implies different
  keys, so an edit to `type`, `title`, `description` or `kb_upstream` there will not survive; change the manifest
  instead. A mirrored document is typed by what it *is* — `Decision Source`, not `Decision Record` — because the
  registers below discover their records by `type:` wherever those sit, and upstream's file would be judged against
  a schema it was never written to. `kb sync` refuses a `type_map` that names a register-owned type.
- **Everything that is not markdown is an asset** — schemas, fixtures, `.mdx` pages, sidebar descriptors. Assets are
  mirrored byte-for-byte and tracked, but never parsed, so they carry no frontmatter and need no `type`.
- **`index.md` and `log.md` are reserved only outside the mirror.** Inside it those names belong to upstream,
  frontmatter and all, and the files are treated as ordinary concepts.
- **The bundle-root `index.md` carries `sync: true`.** That is the marker the `kb sync` commands discover the bundle
  by; the `sync.yaml` itself is what makes the subtree vendored.
- `sync.lock.yaml` is generated: it records the upstream commit the import came from and, per file, a hash of its
  upstream form. Never edit it by hand, and let `kb sync pull` regenerate the index region it maintains.

Mirrored documents are held to a looser standard than authored ones — checks that would judge upstream's frontmatter
or upstream's link rot are relaxed — so review a mirror by reading its diff against upstream, not by trusting a
clean `kb check`.

→ the `kb` skill's [sync reference](../.claude/skills/kb/references/sync.md) for the manifest format and commands.

## Concept documents

Every concept document starts with a YAML frontmatter block.

### Writing style

- Use concise, plain language and short paragraphs.
- Use bullets or numbered steps when listing three or more items.
- Use tables for comparisons that repeat the same fields.
- Avoid repetitive framing and exhaustive prose when a link provides the detail.
- Write each `description` as one short, standalone sentence.
- Follow the style cards in [`.agents/skills/kb/styles/`](../.agents/skills/kb/styles/README.md): `voice.md`,
  `diagrams.md`, and `altitude.md` for every document, plus the register card (`article.md`, `whitepaper.md`,
  or `reference.md`) that the document's `type` selects. The cards apply to new and touched content; do not
  sweep existing prose. `voice.md` sets the audience: junior to early mid-level. Supply background on the
  page, as a summary, as a Glossary or Data Dictionary link (same bundle or co-located sibling is enough to
  skip an inline sidebar), as another kb link, or as an external link (least preferred).
- Prefer a captioned Mermaid diagram (or an SVG asset) over prose narration when the subject is a flow,
  lifecycle, structure, or state machine.
- Size documents to capability stories (`altitude.md`): each capability in flight has one narrative home, a
  Design Note that tells its accurate story and links its research, constraints, open questions, and intents.
  A fine-grained concept must be reachable from a narrative home; an intent must read as a feature definition
  on its own. Split a document only for reuse, an independent version pin, a register boundary, a Glossary, or
  a Data Dictionary, never merely for length.

### Required

- `type` — short string naming the kind of concept (`Playbook`, `Glossary`, `Data Dictionary`, `Design Note`, …).
  This is the only required field of a concept; consumers route, filter, and present on it. Type values are not
  centrally registered, so pick self-explanatory names and reuse the ones already present in the bundle rather than
  inventing near-synonyms.

  Two type values carry extra validation from this repository's tooling rather than from OKF: `Intent` and
  `Decision Record`. See [Registers](#registers) below.

### Recommended

- `title` — human-readable display name. Consumers may derive one from the filename if omitted; supply it anyway.
- `description` — one short sentence. Index generators and search snippets pull from this, so write it to stand alone.
- `resource` — URI uniquely identifying the underlying asset. Omit for abstract concepts.
- `tags` — YAML list of short strings for cross-cutting categorization.

### Optional families

- **Provenance** — `sources`, a list of the materials the concept derives from. Each entry requires `resource` (a
  concrete artifact URL or scope descriptor) and may carry `id` (stable key for per-claim attribution), `title`,
  `author`, `usage_count`, `last_modified`. `usage_window` gives the time range for `usage_count`.
- **Trust** — `generated` (`by` actor, `at` timestamp) and `verified` (a single mapping or a list of
  verification events, each with `by` and `at`).
- **Lifecycle** — `status` (`draft`, `stable` (default), or `deprecated`), `superseded_by` and `stale_after`. See
  [Lifecycle](#lifecycle).
- **Computation** — for `type: Attested Computation` only: `runtime` (required), `parameters` (typed named holes of
  `{ name, type, required }`), `computation`, `executor` (`resource`, `receipt`), `attester`.

Example:

```markdown
---
type: Playbook
title: Publishing a Morphir IR from Elm sources
description: End-to-end steps for turning an Elm model into a published Morphir IR artifact.
tags: [elm, ir, publishing]
status: stable
generated:
  by: human:damianreeves
  at: 2026-07-28T00:00:00Z
---

Prose body starts here.
```

### Lifecycle

To retire a concept, keep the file and set `status: deprecated`. When another concept replaces it, add `superseded_by`
with the path of that concept:

```yaml
status: deprecated
superseded_by: /publishing-ir.md
```

OKF consumers read `superseded_by` only with `status: deprecated`, so `kb check` reports an error when a concept has it
without `status: deprecated`. In the intent and decision registers, the path must also name a record of the same
register. `kb check` covers decisions, and `kb intent check` covers intents.

`stale_after` is an instant. The concept is stale from that instant on, which means that somebody must check it again.
Write one of two forms:

- `2026-12-31` is the start of that day in UTC.
- `"2026-12-31T15:00:00Z"` is an RFC 3339 date-time. It must have an offset.

`kb check` warns when the instant has passed, and when the value is in neither form. `--now` and `--date` fix the
instant that it compares with.

### Extension keys

OKF allows other keys. Name a new one `x-<producer>-<name>`, for example `x-morphir-owner`, because no OKF version will
define a key that starts with `x-`. `kb check` reports any other key that neither OKF nor the registers define, at info
level. A key that is there twice is an error, because only the last value counts.

### Body

The body is CommonMark, with GitHub Flavored Markdown tables and `[^label]` footnotes. Do not depend on other
extensions, because a consumer need not support them.

To cite a source for one claim, use a footnote whose label is the `id` of a `sources` entry:

```markdown
The encoder writes `formatVersion` first.[^ir-spec]

[^ir-spec]: Morphir IR Specification
```

The label must equal the `id` exactly. Consumers find the source through the `id`. They do not read the footnote text.

### Actors

Actor strings follow a fixed convention: `<producer>/<version>` for agents, `human:<id>` for people, and
`process:<id>` for automated processes. Use it in `generated.by` and `verified.by`.

## Registers

Three concept types carry a schema and validation beyond OKF's, because they answer three different questions about
the same work. Picking the wrong one is the most common modelling mistake here.

| Register | `type` | Tense | Lifecycle | Answers |
| -------- | ------ | ----- | --------- | ------- |
| Intent | `Intent` | future | yes | should we do this |
| Capability | `Capability` | present | no | what does the system do |
| Decision Record | `Decision Record` | past | terminal only | why is it shaped this way |

- **Intent** lives in a bundle whose index carries `intent: true`, is numbered `NNNN-slug.md`, and its lifecycle
  obligations are enforced by `kb intent check` — most importantly, releasing requires linking the Capability it
  produced.
- **Capability** is plain prose with no extra schema. It is either true or stale.
- **Decision Record** is numbered `NNNN-slug.md` in a `decisions/` directory, carries `state`, `decided` and
  `supersedes` (ids) and `superseded_by` (the path of the successor), and is validated by `kb check`. **It is immutable**: superseded by a later record
  rather than edited, because its value is the reasoning available at the time.

The distinction that most often needs care is **Decision Record vs Design Note**. A Design Note is updated as
understanding improves — that is what makes it useful. A Decision Record must not be. If the document should change
when you learn more, it is a Design Note.

An id can also have a prefix for its area, as in `UI-0002-slug.md`. The root index of the bundle registers the prefixes in
`record_prefixes`, each with a text that says what it is for. Use `kb intent new --prefix UI` for a new intent. To give an
existing decision or intent a new id, use `kb record rekey` and do not rename the file: the command corrects the references,
and the record keeps its old id in `former_ids`.

Full guidance: [`.claude/skills/kb/references/decisions.md`](../.claude/skills/kb/references/decisions.md), and the
reasoning in [decision 0004](./bundles/morphir/morphir-scala/decisions/0004-decision-records-are-a-third-register.md).

## Glossaries and data dictionaries

A **Glossary** (`type: Glossary`) is the bundle's word list: term, then a short meaning. A **Data Dictionary**
(`type: Data Dictionary`) is the bundle's catalog of named fields, types, flags, or columns. Both use the
reference register. Prefer `glossary.md` and `data-dictionary.md` at the bundle root.

They exist so a Design Note can keep moving. Link the term instead of pausing for a sidebar definition. That
is the right call when the catalog is in the same bundle, or in a co-located sibling (another bundle under the
same grouping directory, such as `kb/bundles/morphir/`). Linking a glossary farther away is still a kb link;
it does not replace naming the term on first use.

Do not copy glossary entries back onto the narrative page. [kb/CONTEXT.md](./CONTEXT.md) is the vocabulary of
`kb/` itself. It is not a bundle concept. Bundle glossaries do not repeat it.

## Cross-linking

- Link concepts with plain markdown links. Prefer **bundle-relative** paths beginning with `/` — they survive file
  moves better than relative paths, which are also permitted. Absolute URLs are fine for external material.
- The meaning of a link — dependency, inheritance, join, "see also" — comes from the surrounding prose, not from the
  link itself. Say what the relationship is.
- Broken links are legitimate *to a consumer*: they mark not-yet-written knowledge, and nothing reading a bundle
  should fail because of one. Do not delete a link merely because its target does not exist yet.
- `kb check` is a producer-side linter, not a consumer, and it reports a dangling link as an **error** — inside one
  repository it is nearly always a typo, and the cost of the occasional false positive is lower than the cost of
  silent rot. Pass `--allow-dangling` to restore OKF's lenient stance where a knowledge base genuinely links forward
  to unwritten work.

## Index files

`index.md` supports progressive disclosure — it lets a reader or agent see what a directory holds before opening
anything in it.

- Frontmatter appears **only** in the bundle-root `index.md`. Every other `index.md` has no frontmatter at all.
- That frontmatter is the bundle metadata. `okf_version: "0.3"` is required here, because the tooling finds bundles by
  it. `title` is the display name, and `description` is one sentence on the scope of the bundle and when to use it.
  `license` is optional: an SPDX expression, or the path of a license file in the bundle.
- The body is one or more headed sections of bulleted entries:

```markdown
## Playbooks

* [Publishing a Morphir IR from Elm sources](/publishing-ir.md) - End-to-end steps for turning an Elm model into a published Morphir IR artifact.
```

- An entry is a bullet that starts with a link. A link in a sentence is not one, so `kb check` still reports a concept that
  only a sentence names.
- Entry descriptions should match the target concept's `description` frontmatter. When you change a `description`,
  run `kb refresh markdown`, which updates the index entries that mirror it.

## Log files

`log.md` is optional and may appear at any level of the hierarchy. It has no frontmatter.

- Date headings use ISO 8601 `YYYY-MM-DD`, newest first.
- Entries are prose bullets, conventionally prefixed `**Update**`, `**Creation**`, or `**Deprecation**` — suggested
  conventions, not requirements.

```markdown
## 2026-07-28
* **Creation**: Added the [IR publishing playbook](/publishing-ir.md).
```

## Adding a new bundle

1. Create `kb/bundles/<bundle-slug>/` — or `kb/bundles/<group>/<bundle-slug>/` — with a kebab-case slug.
2. Write `index.md` with `okf_version: "0.3"`, `title` and `description` in its frontmatter, and a body listing the
   bundle's concepts.
3. Add concept documents. Give every one a `type`; give nearly every one a `title` and `description`.
4. Add `log.md` if the bundle's history is worth tracking.
5. Add the bundle to the **Bundles** table in [README.md](./README.md), using the same description as its `index.md`,
   and to the group's `README.md` if it is in a group.
6. Re-read the [spec](https://github.com/open-knowledge-format/open-knowledge-format/blob/main/SPEC.md) if you are doing
   anything the sections above do not cover — this file is a working summary, not a replacement.

## Consuming a bundle

Agents should discover concepts by reading `index.md` first, route on `type`, follow cross-links to build up domain
understanding, and check `status` and `stale_after` before treating content as current. Content marked `draft` or past
its `stale_after` instant is a lead, not a fact. Content marked `deprecated` is kept for history; follow its
`superseded_by` when it has one. For `Attested Computation` concepts, bind parameters to the sanctioned
computation and submit it to the declared executor rather than reimplementing the logic — the separation between
agent-authored values and machine-sanctioned logic is the point.

## House rules

- Bundle content is knowledge, not build input. Do not wire `kb/` into `build.mill` or any `package.mill.yaml`.
- Do not put secrets, credentials, or customer data in a bundle. These files are public.
- Scratch work, spikes, and planning artifacts belong in `.dev/` (gitignored), not in `kb/`. A bundle holds knowledge
  that has settled.
- The CLA and no-tool-attribution rules in the root [AGENTS.md](../AGENTS.md) apply to changes here exactly as they do
  to code.
