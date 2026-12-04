# Proposal

## Why

A record id says only the order in which a record was written. Two branches that each add a record take the same next
number: today, `0035` and `0036` each name two intents. The check commands already accept an id with an area in front, such
as `UI-0002`, when the root index of the bundle registers the prefix. No bundle registers one yet, because the other
commands read an id from its leading digits and would not find the record.

An existing record also needs a way to get such an id. By hand, that is a new file name, a new heading, and each link,
`superseded_by` and `supersedes` that names the record. One that is forgotten breaks a link, or names another record
without any error.

## What Changes

**`kb` tool**

- Every command that takes or shows a record id accepts `UI-0002`, `ui-2` and `0002`: `decision list`, `decision show`,
  and all `intent` commands.
- `kb intent new --prefix UI` gives the next number of that prefix. Without the option, it gives the next plain number, as
  today.
- **New command:** `kb record rekey <record> --prefix UI` gives a record a new id with the next free number, and
  `--id UI-0007` gives exactly that one. It shows what would change. With `--write`, it makes the changes, when `kb/bundles`
  has no uncommitted changes.
- A rekeyed record keeps its old id in the new key `former_ids`, so `kb intent show 0036` still finds it when no other
  record has the id now.

**Hosting library (`morphir-knowledge-hosting`)**

- `KnowledgeStore`, a reader that can also write Markdown files, over memory and a disk. A write fails when any file of the
  knowledge directory changed after the plan was made.
- `RecordEditor`, which plans a new id for a record: the file, the heading, the links and the record references. It refuses a
  plan after which a reference names something else, or a check reports more.

**OKF library (`morphir-knowledge-okf`)**

- A `Register` reads an id from a text or a file name, finds the records that an id can mean, with their former ids, and
  gives the next free id.

**Knowledge base**

- The intent bundle registers its first prefixes: `ENG` (engines), `EXT` (extensions), `KB` (the knowledge base), `RULE`
  (rules) and `UI` (screens).
- `0036-local-web-host-and-github-connection-settings.md` becomes `UI-0001-…`.
- `0035-local-web-host-and-github-connection-settings.md` is deleted. It is an old copy of `0036`: only the number, the
  state and one date are different. After that, no two intents share an id.

**Not in this change**

- A new id for any other record. Old numbers stay valid, and each later rekey is a decision of its own.
- Text in other files, such as “intent 0036” in a code comment. The command lists those lines and does not change them.
- A new id for several records at one time.
- The move of the other commands to the library's loader (`morphir-pax`), and the JSON-RPC process (`morphir-p5t`).

## Capabilities

### New Capabilities

- `knowledge-base-records`: how the kb commands find, create and rekey records.

### Modified Capabilities

- `okf-registers`: a register finds records by an id or a former id, and gives the next free id.
- `knowledge-hosting`: a host can supply a store that writes, and plan a new id for a record.

## Tracking

Beads issue `morphir-nhx`.

## Pull requests

Two pull requests, in this order: the two libraries, and then the tool with the first prefixes. Each one is green without
the next.

## Impact

- Code: `morphir/knowledge/okf`, `morphir/knowledge/hosting` on three platforms, and `tools/kb`.
- Data: two intent files, the intent index and the files that link to them.
- Compatibility: the library changes are additive. The JSON output of the commands keeps its fields, and `id` can now have
  a prefix.
- Documentation: the skill guides, `kb/AGENTS.md`, which says today that no bundle registers a prefix, and the library
  READMEs.
