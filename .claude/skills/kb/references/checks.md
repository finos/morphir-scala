# `kb check` and `kb intent check` — Findings and Fixes

The rules come from three places. The OKF rules are those of
[`morphir-knowledge-okf`](../../../../morphir/knowledge/okf/README.md), under the same names. The rules for decisions and
intents are in [`morphir-knowledge-hosting`](../../../../morphir/knowledge/hosting/README.md). The house rules of this
repository and the `sync-*` rules are in `tools/kb`. [`KbCheck.scala`](../../../../tools/kb/src/KbCheck.scala) selects the
rules and their severities.

There are two families. **Structural** checks ask whether the knowledge base obeys OKF and the conventions in
[kb/AGENTS.md](../../../../kb/AGENTS.md). **Provenance** checks ask whether commit-pinned sources still line up with
the reference checkouts under `.refs/`.

Everything is offline. Provenance runs `git` against local checkouts; it never reaches the network. If `.refs/` is
absent, provenance checks are skipped silently.

Exit code is non-zero when there is at least one error, or with `--strict`, at least one warning.

A file or a directory whose name starts with `.` is not part of a bundle (OKF v0.3 §3.2), and the checks do not read it.
They also do not go through a symbolic link below `kb/bundles/`.

---

## Errors

| Check | Means | Fix |
| ----- | ----- | --- |
| `concept-missing-type` | A file has frontmatter but no `type`, the one field OKF requires of a concept | Add `type:`. Reuse a type already used in the bundle rather than coining a near-synonym |
| `concept-no-frontmatter` | An authored `.md` file inside a bundle has no frontmatter block. Repository policy: OKF consumers skip the file | Add frontmatter, or move the file out of the bundle if it is not a concept |
| `frontmatter-invalid` | The YAML did not parse, so no other rule sees the document | Read the message; usually an unquoted `:` in a title or description |
| `frontmatter-duplicate-key` | A frontmatter mapping has a key more than one time. Only the last value counts | Keep one |
| `subindex-has-frontmatter` | A non-root `index.md` carries frontmatter | Delete it. Only the bundle-root `index.md` has frontmatter |
| `log-has-frontmatter` | A `log.md`, at any level, carries frontmatter | Delete it. Bundle metadata goes in the bundle-root `index.md` |
| `log-undated-section` | A `##` heading of a `log.md` is not a real `YYYY-MM-DD` date | Write the date of the change |
| `link-broken` | Nothing is at the destination of a link, in the bundles or in the rest of the repository | Fix the path. Bundle-relative links start at the **bundle** root, not the kb root |
| `readme-in-bundle` | A `README.md` sits inside a bundle. Repository policy: OKF consumers skip the file, so they never read it | Move its content into `index.md`. `README.md` belongs to grouping directories |
| `stray-markdown` | A `.md` file under `bundles/` belongs to no bundle | Either its directory is missing `okf_version` in `index.md`, or the file is misplaced |
| `link-escapes-bundle` | A bundle-relative link climbs above the bundle root with `..` | Use an ordinary relative path to reach another bundle. Such a link often still resolves, so `link-broken` stays silent while the link means something other than it says |
| `decision-no-id` | A decision record's filename does not start with an id | Rename it `NNNN-slug.md` or `PREFIX-NNNN-slug.md` |
| `decision-duplicate-id` | Two decision records in one bundle share an id | Give one a new id with `kb record rekey`. Ids are unique per bundle, not globally |
| `decision-prefix-unregistered` | The root index of the bundle does not register the prefix of the id, such as `UI` in `UI-0002` | Correct the filename, or register the prefix in `record_prefixes` with a text that says what it is for |
| `record-prefix-invalid` | An entry of `record_prefixes` in a root index is not an upper-case prefix with a text | Write `UI: What it is for` |
| `decision-state-unknown` | A decision record has no `state`, or one that is not recognized | One of `Proposed`, `Accepted`, `Superseded`, `Withdrawn` |
| `decision-superseded-no-successor` | `state: Superseded` with no `superseded_by` | Name the record that replaced it, or a reader has nowhere to go |
| `decision-superseded-unknown` | `superseded_by` names no decision record in the bundle | Write the path of the successor, e.g. `/decisions/0009-some-slug.md` |
| `superseded-by-not-deprecated` | A concept has `superseded_by` but not `status: deprecated` | Add `status: deprecated`. OKF consumers read `superseded_by` only with it |
| `decision-supersedes-unknown` | An entry of `supersedes` names no record in the bundle | Write the id, or the complete filename without `.md` |
| `decision-withdrawn-no-reason` | `state: Withdrawn` with no `reason` | Say why. A withdrawal without a reason is worthless six months on |
| `sync-projection-broken` | A mirrored file cannot be reduced to its upstream form — its `# kb:begin` … `# kb:end` region is damaged | See below |
| `sync-lock-drift` | `sync.lock.yaml` lists a mirrored file that is not in the mirror | See below |
| `sync-manifest-invalid` | A bundle has a `sync.yaml` this tooling refuses — most often a `type_map` naming a type one of the registers owns | See below |

A broken link is an error here even though OKF treats dangling links as "not-yet-written knowledge" — because OKF is
describing *consumers*, and this is a producer-side linter. Nothing reading a bundle should fail on a dangling link;
a linter may still complain about one. Within a single repository a dangling link is nearly always a typo, and the
cost of the occasional false positive is lower than the cost of silent rot.

`readme-in-bundle` and `concept-no-frontmatter` are errors for the same reason. OKF v0.3 lets a bundle hold an untyped
`.md` file, and consumers skip it. Here, such a file is nearly always a concept that lost its frontmatter, or an
orientation page that nobody will read.

Where a knowledge base genuinely links forward to unwritten work, `kb check --allow-dangling` downgrades it to a
warning. Otherwise, if you mean to point at something unwritten, say so in prose rather than linking.

---

## Warnings

| Check | Means | Fix |
| ----- | ----- | --- |
| `concept-missing-title` | No `title` | Add one. Consumers otherwise fall back to the filename |
| `concept-missing-description` | No `description` | Add one sentence. Index generators and search snippets read it |
| `concept-not-indexed` | No index of the bundle has an entry for the concept. An entry is a bullet that starts with a link. A link in a sentence is not one | `kb refresh markdown --add-missing` writes the bullet |
| `index-description-drift` | The text of an index entry is missing, or differs from the target concept's `description` | `kb refresh markdown` corrects it. The hint prints what the concept says |
| `status-unknown` | `status` is not `draft`, `stable` or `deprecated` | Use one of those, or drop the field |
| `stale-after-passed` | The check ran at or after the `stale_after` instant | Re-read the source, refresh the content, and push the date out — or drop the field if the content has settled |
| `stale-after-malformed` | `stale_after` is neither a date nor a date-time with an offset. OKF consumers never treat such content as fresh | Write `YYYY-MM-DD`, or an RFC 3339 date-time such as `"2026-12-01T15:00:00Z"` |
| `duplicate-title` | An earlier concept of the bundle has the same title, without letter case | Retitle one. Duplicate titles make search results ambiguous |
| `log-not-newest-first` | A section of a `log.md` is after an older one | Put the newest date first |
| `citation-unresolved` | A footnote in the text has no `sources` entry with that `id` | Add the source, or correct the label. The two must be equal |
| `source-incomplete` | A `sources` entry has no `resource` | Add it. OKF requires it |
| `source-duplicate-id` | Two `sources` entries have the same `id` | Give each its own |
| `path-field-v02-fallback` | A path field, such as `superseded_by`, resolves only from the bundle root, as in OKF v0.2 | Write it with a leading `/`, or relative to the file |
| `license-invalid` | The `license` of a root index is not an SPDX expression and not a file of the bundle | Write one of the two |
| `figure-caption-missing` | A Mermaid diagram, or an image in a paragraph of its own, has no numbered caption directly after it | Add `**Figure N:** <what to notice>` |
| `figure-number-out-of-sequence` | The captions of a document are not numbered 1, 2, 3 in order | Number them again |
| `source-commit-drift` | A source is pinned at one commit but the `.refs/` checkout is at another | See below |
| `source-path-missing` | A pinned source path no longer exists at the checkout's HEAD | The file moved or was deleted upstream. The pinned URL still resolves on GitHub |
| `decision-decided-missing` | A decision record has no valid `decided` date | Add `decided: YYYY-MM-DD`. Without it the records cannot be read in sequence |
| `decision-supersede-not-mutual` | A supersession link points only one way — either a record supersedes another that does not name it in `superseded_by`, or a record names a successor that does not list it in `supersedes` | Write both halves. One-way supersession is how a chain silently breaks — the old record still reads as current |
| `superseded-by-id` | An intent or a decision record names its successor by id. OKF reads the value as a path | Write the path that the finding gives. Ids are accepted for one release only |
| `link-broken-upstream` | A link in a **mirrored** document does not resolve | Upstream's own link rot. Fix it upstream and export, or leave it |
| `sync-untracked` | Upstream has a file a manifest mapping selects, and `sync.lock.yaml` does not list it | `kb sync pull` imports it |
| `sync-upstream-drift` | Upstream has moved on since the last import, and the local copy has no edits | `kb sync pull` takes it. Nothing here is lost — that is what "no edits" means |
| `sync-diverged` | A mirrored file changed both here and upstream since the last import | Reconcile by hand; `kb sync diff <path>` shows both sides. `kb sync pull --theirs` discards the local side |
| `sync-deleted-upstream` | A mirrored file is no longer present upstream | `kb sync pull --prune` removes it here too, if that is what you want |
| `sync-deleted-upstream-edited` | Gone upstream, but carrying local edits — an **error**, because the edit is unrecoverable if discarded | Restore the file upstream and export, or revert the edit. Nothing prunes or overwrites it in the meantime. |
| `sync-injection-stale` | A mirrored file's `# kb:begin` block does not say what `sync.yaml` now implies — usually a `type_map` edit that was never applied | `kb sync pull` rewrites the block in place. Keys you added inside the fence are kept |

### What `kb intent check` adds

It reports findings about every bundle whose root index has `intent: true`. `record-prefix-invalid`, `superseded-by-id` and
`superseded-by-not-deprecated` are the same as above.

| Check | Severity | Means |
| ----- | -------- | ----- |
| `intent-state-missing` | error | There is no `state`, or it is not a known one. `in-progress` is the same as `InProgress` |
| `intent-kind-missing` | error | There is no `kind`, or it is not a known one |
| `intent-created-missing`, `intent-state-since-missing` | error | There is no such date in the form `YYYY-MM-DD` |
| `intent-prefix-unregistered` | error | The root index does not register the prefix of the id |
| `intent-released-no-capability` | error | Released work that a user sees names no `capability` |
| `intent-capability-malformed`, `intent-capability-unresolved` | error | The `capability` is not `bundle-label:/path.md`, or names no concept |
| `intent-cancelled-no-reason` | error | A cancelled intent has no `reason` |
| `intent-superseded-no-successor`, `intent-superseded-unknown` | error | A superseded intent has no `superseded_by`, or it names no intent of the bundle |
| `intent-duplicate-id` | warn | Another intent of the bundle has the same id, because two branches each took the next number. Give one a new id with `kb record rekey` |
| `intent-released-no-capability-internal` | warn | Released internal work names no `capability`. That is correct when there is nothing to learn |
| `intent-stale` | warn | The intent is in an active state for longer than `stale_after_days` of its bundle, or 60 days |
| `intent-artifact-not-purl` | warn | An entry of `artifacts` is not a Package URL |
| `intent-no-system`, `intent-no-capability-bundle` | warn | The root index does not have `system` or `capability_bundle` |

### On `superseded_by`

`superseded-by-not-deprecated` applies to every authored concept in `kb check`, and to the intent bundles in
`kb intent check`. `superseded-by-id` applies to both registers. `kb check` reports it for decision records, and
`kb intent check` for intents, with `intent-superseded-unknown` for a path or an id that names no
intent in the bundle. `mise run kb:check` runs both commands.

### On `stale_after`

The value is an instant, read exactly as written, quoted or not. `YYYY-MM-DD` is the start of that day in UTC. Any
other value must be an RFC 3339 date-time with an offset. A concept is stale from that instant on.

The check measures at the current instant. `--now <instant>` measures at another one, and `--date <YYYY-MM-DD>`
measures at the start of that day in UTC. `--now` wins when both are given.

### On `index-description-drift`

This is the check that fires most, and it is worth understanding rather than suppressing. An index is a
progressive-disclosure surface: a reader decides whether to open a concept based on the bullet. When the bullet and
the concept's own `description` say different things, one of them is stale — and there is no way to tell which from
the outside. Keeping them identical makes the index mechanically derivable and the drift detectable.

Comparison is lenient about markup, case, whitespace, line breaks and a trailing full stop. It is not lenient about
wording, and an entry without a text is drift too.

### On `source-commit-drift`

Drift is **not** automatically a problem. A concept records what a source said at a particular commit; that remains
true even after the source moves on. Drift means "the upstream has changed since this was written", which is a prompt
to check whether the change affects the concept — not an instruction to rewrite it.

Two legitimate responses:

- Re-read the source at the new HEAD and update the concept, re-pinning to the new commit.
- Leave the pin alone and accept it as historical, if the concept is explicitly about what the source said then.

### On the `sync-*` checks

These run for every bundle carrying a `sync.yaml` — → [sync.md](sync.md) for the mechanism. They take the same
stance as `source-commit-drift`, for the same reason: drift is a prompt, not a failure. A mirror that has moved
apart from upstream is the normal state of anything being worked on, and the tooling's job is to tell you *which
way* it moved, not to insist you reconcile it now.

Two are errors because they are the states in which an export would send the wrong bytes, and a third because it is a
manifest no command will accept:

- **`sync-projection-broken`.** The `# kb:begin` … `# kb:end` region is the only part of a mirrored file the
  knowledge base owns, and removing exactly that region is what recovers upstream's bytes. When the fence is
  damaged — unmatched, or closing before it opens — that removal cannot be trusted, so it is refused rather than
  guessed at. Restore the fence by hand, or re-run `kb sync pull --theirs` for the bundle to take upstream's copy
  and re-inject. Any local edit to that file is lost by the second route, so check `kb sync diff <path>` first.
- **`sync-lock-drift`.** The lockfile names a file the mirror does not have, so the two disagree about what is
  vendored. `kb sync pull` restores it from upstream. If upstream dropped the file deliberately, `kb sync pull
  --prune` removes the entry instead.
- **`sync-manifest-invalid`.** The manifest itself is refused, so no sync command will run — this finding is how you
  see that from `kb check` rather than only from `kb sync`. The usual cause is a `type_map` entry naming a type a
  register discovers by, such as `Decision Record`: a mirrored document injected with one is pulled into that register
  and judged against a schema it was never written to. Type a mirrored file by what it *is* — `Decision Source` — and
  → [sync.md](sync.md#type_map-may-not-name-a-register-owned-type) for why the constraint is general.

`sync-injection-stale` also fires without a checkout: it compares the file on disk against what the manifest implies,
which needs nothing from upstream. That is the point — a `type_map` edit that was never applied is otherwise invisible,
because status compares projected forms and the injected block is stripped before the comparison.

Without a reference checkout under `.refs/` — or with `--no-provenance` — only those four can fire. The other four
are all comparisons against upstream, and there is nothing to compare against.

Mirrored documents are also held to a shorter list of rules than authored ones, because their frontmatter and their text
belong to upstream, and nobody here can correct them. Only these rules apply to them, next to the `sync-*` rules:

- `frontmatter-invalid` and `frontmatter-duplicate-key`
- `concept-missing-type`, with a different message: `kb sync pull` injects `type`, so its absence means the injection
  failed
- `link-escapes-bundle` and `link-broken-upstream`
- `concept-not-indexed`
- `source-ref-missing`, `source-commit-drift` and `source-path-missing`

A mirrored record is not a record of the registers, so its id and its successor do not count. An `index.md` in a mirror
that cannot be parsed also stops `concept-not-indexed` for its bundle until it is corrected.

What is *not* relaxed is `concept-not-indexed`. Mirrored concepts must still be reachable from an index, which is
why `kb sync pull` regenerates the bundle index below its `<!-- kb:sources -->` marker.

---

## Info

| Check | Means |
| ----- | ----- |
| `frontmatter-unknown-key` | A frontmatter key that neither OKF v0.3 nor a register defines. Keys that start with `x-` are OKF extension keys and are not reported. A key of the bundle metadata, such as `license`, is an unknown key in a concept |
| `okf-version-unknown` | The root index has an `okf_version` that the library does not know |
| `source-ref-missing` | No reference checkout exists for a pinned GitHub source, so it could not be verified. Add one with `/squire reference repo add` |

Info findings are hidden unless you pass `--verbose`.

---

## Findings about the check itself

These are about a defect of the tool, and not about a document. The path is `(configuration)`, or `(profile <name>)`:
`rule-failed`, `profile-invalid`, `profile-conflict`, `validation-config-unknown-rule`, `rule-override-refused`,
`rule-disabled` and `rule-pack-invalid`. Correct `tools/kb` or the library.

---

## What `check` cannot do

It finds *mechanical* inconsistency. It cannot tell you that two concepts assert contradictory things, that a concept
is misleading, or that a bundle is missing knowledge it ought to have. Those need reading.

→ [divergence.md](divergence.md)
