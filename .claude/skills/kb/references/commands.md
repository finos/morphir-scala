# `kb` Command Reference

All commands take `--kb <path>` (the `kb/` directory of the repository by default) and `--json`. The launcher works from
any directory. A relative path in an option, such as `--out` or `--refs`, starts at the root of the repository.

`--json` writes structured output on stdout; Mill's progress goes to stderr. Pipe freely:

```bash
.claude/skills/kb/kb check --json | jq '.findings[] | select(.severity=="error")'
```

---

## `list`

Bundles, their OKF version, concept count and title.

| Flag | Meaning |
| ---- | ------- |
| `--bundle <name>` | List that bundle's concepts instead. Accepts `morphir-ir-v3` or `morphir/morphir-ir-v3` |

```bash
.claude/skills/kb/kb list --bundle morphir-ir-v3
```

JSON gives `{root, bundles[{label, name, group, okfVersion, title, description, concepts, subIndexes, hasLog}]}`, or
with `--bundle`, `{bundle, concepts[...]}`.

---

## `show`

One document: frontmatter, outbound links, heading outline.

| Flag | Meaning |
| ---- | ------- |
| `--path <p>` | Required. Bundle-relative (`/naming.md`) or any path suffix (`morphir-ir-v3/naming.md`) |
| `--bundle <name>` | Disambiguates a bundle-relative path when several bundles share it |
| `--body` | Include the document body |

```bash
.claude/skills/kb/kb show --path /naming.md --bundle morphir-ir-v3
```

---

## `search`

| Flag | Meaning |
| ---- | ------- |
| `--query <text>` | Matches titles, descriptions, types, tags and paths, case-insensitively |
| `--body` | Also search prose, reporting matching line numbers |
| `--type <t>` | Filter by frontmatter `type` |
| `--tag <t>` | Filter by tag; repeatable, all must match |
| `--status <s>` | Filter by `status` |
| `--bundle <b>` | Restrict to one bundle |
| `--index` | Search through the SQLite index (FTS5) instead of scanning — bodies included, ranked by relevance |
| `--limit <n>` | Row cap when using `--index` (default 20) |
| `--db <path>` | Index location (default `<repo>/.dev/kb/index.db`) |

Filters combine, and any of them works without `--query` — `--status draft` alone lists every draft concept.

```bash
.claude/skills/kb/kb search --tag v4 --status draft
```

```bash
.claude/skills/kb/kb search --query "format version" --body
```

---

## `check`

Runs every check and exits non-zero when there are errors.

| Flag | Meaning |
| ---- | ------- |
| `--verbose` | Include info-level findings |
| `--strict` | Exit non-zero on warnings too |
| `--allow-dangling` | Dangling links become warnings — OKF's stance that they mark not-yet-written knowledge |
| `--refs <path>` | Reference checkout root (default `<repo>/.refs`) |
| `--no-provenance` | Skip the `.refs/` comparison entirely |
| `--now <instant>` | Measure `stale_after` at this instant: RFC 3339 with an offset. Wins over `--date` |
| `--date <YYYY-MM-DD>` | Measure `stale_after` at the start of this day in UTC. The default is the current instant |
| `--out <path>` | Write the report to a file instead of stdout. Put these under `.dev/` |

```bash
.claude/skills/kb/kb check --verbose
```

```bash
.claude/skills/kb/kb check --json --out .dev/kb/out/check.json
```

→ [checks.md](checks.md) for what each finding means.

---

## `index`

Builds the SQLite index over the knowledge base.

| Flag | Meaning |
| ---- | ------- |
| `--status` | Report when the index was built and which files changed since, instead of rebuilding |
| `--db <path>` | Database location (default `<repo>/.dev/kb/index.db`) |

```bash
.claude/skills/kb/kb index
```

```bash
.claude/skills/kb/kb index --status
```

→ [index-db.md](index-db.md) for the schema and worked queries.

---

## `refresh`

Brings derived state back in line with the markdown. There are two kinds of it, and `kb refresh` on its own does
both: rewrites index bullets that have drifted from their concept's `description`, then rebuilds the SQLite index if
anything changed.

```bash
.claude/skills/kb/kb refresh
```

```bash
.claude/skills/kb/kb refresh --dry-run
```

### Narrowing it

Either a subcommand or a flag. They are the same operation; the subcommands just read better.

| Form | Does |
| ---- | ---- |
| `kb refresh` | Both halves |
| `kb refresh markdown` (alias `md`) | Index bullets only — same as `kb refresh --no-db` |
| `kb refresh db` (alias `index`) | SQLite index only — same as `kb refresh --no-markdown` |

### Flags

| Flag | `refresh` | `refresh markdown` | `refresh db` |
| ---- | :-------: | :----------------: | :----------: |
| `--dry-run` — report, write nothing | ✓ | ✓ | ✓ |
| `--force` — rebuild even when up to date | ✓ | | ✓ |
| `--add-missing` — append entries for unindexed concepts | ✓ | ✓ | |
| `--section <s>` — section for appended entries (default `Orientation`) | ✓ | ✓ | |
| `--db <path>` — database location | ✓ | | ✓ |
| `--no-markdown` / `--no-db` — narrow the scope | ✓ | | |

```bash
.claude/skills/kb/kb refresh markdown --add-missing --section "Design rationale"
```

```bash
.claude/skills/kb/kb refresh db --force
```

Description drift is fixed automatically because the repair is purely mechanical — the bullet is *supposed* to mirror
the description, so there is only one right answer. Only the trailing text is rewritten; the link is preserved
verbatim, so a hand-written link title survives.

Appending a **missing** entry means choosing which section it belongs under, which is a judgement call, so it is
opt-in via `--add-missing`. Without that flag, unindexed concepts are reported and left alone.

When the markdown changes, the knowledge base is reloaded before the database is rebuilt, so the index always
reflects what ended up on disk.

---

## `query`

Read-only SQL over the index.

| Flag | Meaning |
| ---- | ------- |
| `--sql <sql>` | Required. `SELECT`, `WITH`, `PRAGMA` or `EXPLAIN`; anything else is refused |
| `--db <path>` | Database location |

```bash
.claude/skills/kb/kb query --sql "SELECT type, count(*) FROM v_concept GROUP BY type ORDER BY 2 DESC"
```

---

## `new-bundle`

| Flag | Meaning |
| ---- | ------- |
| `--name <slug>` | Required. Slugified if it is not already kebab-case |
| `--title <t>` | Required |
| `--description <d>` | Required. One sentence — it becomes the bundle's `description` |
| `--group <g>` | Grouping directory under `bundles/`, e.g. `morphir` |
| `--okf-version <v>` | Defaults to `0.3` |
| `--date <YYYY-MM-DD>` | Override today's date in the log entry |

```bash
.claude/skills/kb/kb new-bundle --group morphir --name morphir-ir-v5 \
  --title "Morphir IR v5" --description "The v5 IR specification."
```

Creates `index.md` and `log.md`. It does **not** update `kb/README.md` or the group's `README.md` — it prints a
reminder instead, because that wording is a judgement call.

---

## `add-concept`

Creates the concept, inserts an index bullet, and appends a log entry.

| Flag | Meaning |
| ---- | ------- |
| `--bundle <b>` | Required |
| `--path <p>` | Required. Within the bundle: `naming.md`, or `design/naming.md` for a subdirectory |
| `--type <t>` | Required. The one universally required OKF field |
| `--title <t>` | Required |
| `--description <d>` | Required. Also becomes the index bullet text |
| `--tag <t>` | Repeatable |
| `--status <s>` | `draft`, `stable` or `deprecated` |
| `--source <s>` | Repeatable. `URL`, `id=URL`, or `id=URL=Title` |
| `--section <s>` | Index heading to file under. Defaults to `Orientation`; the section is created if absent |
| `--generated-by <a>` | Actor for `generated.by`, e.g. `process:kb-seed` |
| `--date <YYYY-MM-DD>` | Override today's date |

```bash
.claude/skills/kb/kb add-concept --bundle morphir/morphir-ir-v3 --path naming.md \
  --type "Specification Section" --title Naming \
  --description "Name, Path, QName and FQName." \
  --tag morphir --tag ir --status stable --section "Identity and structure" \
  --source "ir-spec=https://github.com/finos/morphir/blob/<sha>/docs/spec/ir/morphir-ir-specification.md=Morphir IR Specification"
```

A concept whose path is in a subdirectory is filed in that subdirectory's `index.md` when one exists, otherwise in
the bundle root index.

The body is a stub with a `TODO` comment. Write it yourself — → [authoring.md](authoring.md).

---

## `sync …`

Mirrors an upstream repository into a bundle and projects edits back out. The *mechanism* — the manifest, the
lockfile, the fenced frontmatter block, the state model — is documented in [sync.md](sync.md); this is the flag
reference.

All four take these:

| Flag | Meaning |
| ---- | ------- |
| `--bundle <b>` | Bundle to sync. Defaults to the one whose root `index.md` declares `sync: true` |
| `--refs <path>` | Reference checkout root (default `<repo>/.refs`). The upstream checkout is `<refs>/<upstream.refs_path>` |

`pull` and `diff` fail with guidance when that checkout is absent, as does `push` unless `--to` names somewhere
else. `status` does not — it falls back to comparing the mirror against the lockfile alone.

### `sync status`

What has moved, here and upstream. Clean files are omitted unless you ask for them.

| Flag | Meaning |
| ---- | ------- |
| `--no-upstream` | Do not consult the upstream checkout — compare the mirror against the lockfile only |
| `--verbose` | List clean files too |
| `--strict` | Exit non-zero when anything is `diverged`, `unreadable`, or carrying a stale injected block |

A file whose `# kb:begin` block no longer matches `sync.yaml` is listed as `[injection stale]` whatever its state,
and is counted separately in the summary. That comparison needs no upstream checkout, so `--no-upstream` still makes
it.

```bash
.claude/skills/kb/kb sync status
```

JSON gives `{files[{path, kind, state, detail, injectionStale}], summary{<state>: <count>}}`.

### `sync pull`

Imports upstream, re-injects any block the manifest no longer implies, rewrites `sync.lock.yaml`, then regenerates
the bundle index below the `<!-- kb:sources -->` marker. `base_commit` is the checkout's current HEAD.

Re-injection is reported under its own verb, `re-injected`, and is what makes a `type_map` edit take effect on files
that are already clean. It rewrites only the fenced region — keys added inside the fence by hand are kept, and the
bytes an export would send are unchanged.

| Flag | Meaning |
| ---- | ------- |
| `--dry-run` | Report what would change without writing anything — no files, no lockfile, no index |
| `--theirs` | Take upstream's version of files that changed on both sides. Without it, those are refused and listed |
| `--prune` | Delete mirrored files upstream has removed, and drop their lockfile entries |
| `--date <YYYY-MM-DD>` | Override today's date in `imported_at` and the generated index |

```bash
.claude/skills/kb/kb sync pull --dry-run
```

```bash
.claude/skills/kb/kb sync pull --theirs --prune
```

### `sync push`

Projects each locally-edited file back to its upstream form and writes it into a checkout. It writes files and
stops — branching, validating and opening a pull request are separate, explicit steps.

| Flag | Meaning |
| ---- | ------- |
| `--to <path>` | Checkout to write into (default: the reference checkout) |
| `--dry-run` | Report what would be written without writing anything |
| `--include-diverged` | Also export files that changed upstream since the last import |

Exits non-zero if any path was refused. Note that `push` compares the mirror against the lockfile only and never
reads upstream, so a file that moved on both sides presents to it as a local change and is exported regardless of
`--include-diverged`. Run `sync status` first when that distinction matters.

```bash
.claude/skills/kb/kb sync push --dry-run
```

### `sync diff`

`git diff` between upstream's copy of a file and the **upstream form** of ours — the bytes an export would send,
with the kb frontmatter block removed.

| Flag | Meaning |
| ---- | ------- |
| `--path <p>` | Mirrored path, relative to the mirror root. Also accepted positionally |

```bash
.claude/skills/kb/kb sync diff docs/spec/draft/types.md
```

---

## `intent …`

Intent management. The *process* — states, kinds, obligations, when to reach for what — is documented in the
[`intent` skill](../../intent/SKILL.md); this is the flag reference.

| Command | Flags |
| ------- | ----- |
| `intent init` | `--name` (default `intent`), `--system <purl>`, `--capability-bundle <label>`, `--stale-after-days` |
| `intent new` | `--title`, `--description`, `--kind` (all required), `--prefix`, `--breaking`, `--issue`, `--tag` |
| `intent list` | `--state`, `--kind`, `--breaking`, `--open`, `--user-visible` |
| `intent show <id>` | — |
| `intent check` | `--strict`, `--date` |
| `intent refine <id>` | — |
| `intent start <id>` | — |
| `intent move <id>` | `--state <State>` |
| `intent release <id>` | `--capability bundle:/path.md`, `--artifact <purl>` (repeatable) |
| `intent cancel <id>` | `--reason` |
| `intent supersede <id>` | `--by <id>` |

Ids are positional — `kb intent start 0007`, not `--id 0007`. An id can be in any letter case and without the zeros in
front, so `7` is `0007` and `ui-1` is `UI-0001`. The file name without `.md` works too, and is the way to name one of two
intents that share an id: with the id, the command fails and lists both. All commands take `--json` and `--date`.

With `--prefix UI`, a new intent gets the next free `UI-…` id. The root index of the bundle must register the prefix in
[`record_prefixes`](./decisions.md#prefixes). Without the option, it gets the next number.

When no intent has the id now, `intent show` finds the one that had it, and says so on stderr. The other commands fail and
name the new id.

```bash
.claude/skills/kb/kb intent new --title "WASM linking" --description "Link Scala.js output as a WASM module." --kind feature
```

```bash
.claude/skills/kb/kb intent release 0007 --capability morphir/morphir-scala:/wasm-linking.md
```

`intent supersede` takes the successor's id and writes its path, with `status: deprecated`. Moving an intent out of `Superseded` removes both keys.

The transition verbs refuse up front when the target state's obligation is unmet, rather than letting `check` catch
it later. Run `kb refresh` afterwards to regenerate the intent index.

---

## `record rekey`

Gives one decision record or intent a new id, with every reference to it. Without `--write` it only shows what would change.

| Flag | Meaning |
| ---- | ------- |
| `--prefix <P>` | The next free id of this prefix, such as `UI`. The root index of the bundle must register it |
| `--id <id>` | Exactly this id, such as `UI-0007` or `0045`. Give `--prefix` or `--id`, not both |
| `--write` | Write the files |

The record is positional: its id, its file name without `.md`, or `bundle-label:/path.md`, which is always unambiguous.

```bash
.claude/skills/kb/kb record rekey 0036-local-web-host-and-github-connection-settings --prefix UI
```

The output has three lists: each line that changes, the lines that have the old file name, and the lines that mention the old
id. The command does not change the lines of the last two lists. Most are in text, where only a person can know which record
the author meant. They include the tracked files outside `kb/bundles`, where the command searches for the old file name, and
for the old id after the word `intent` or `decision`. Read them, and correct those that are links.

There is no change when a reference would get another target, or when `kb check` or `kb intent check` would report more. The
error then names the file and the line to correct first, such as a link from a mirrored document.

`--write` needs `kb/bundles` in a git repository without uncommitted changes, so that git can restore every file. After it
wrote the files, the command reads them and compares again. If that fails, the error has the command that restores them. Run
`kb refresh` afterwards, because the generated index of the intents sorts by id.

JSON gives `{kind, bundle, oldId, newId, oldFile, newFile, written, changes[{file, line, before[], after[]}],
repositorySearched, mentions[{kind, file, line, text}]}`. The `kind` of a mention is `file-name` or `id`.
