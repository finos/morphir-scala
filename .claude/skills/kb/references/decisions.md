# `kb decision` — Decision Records

A **Decision Record** is an architectural decision recorded as prose: what was decided, which alternatives were
rejected, and under what condition it should be revisited. It is the knowledge base's third register.

| Register | Tense | Lifecycle | Answers |
| -------- | ----- | --------- | ------- |
| Intent | future | yes | should we do this |
| Capability | present | no | what does the system do |
| **Decision Record** | past | terminal only | why is it shaped this way |

**Records are immutable once published.** After a record reaches the trunk, it is superseded by a later record
rather than edited. That is the whole point: its value is the reasoning that was available at the time, which an
edit destroys. A record still on its authoring branch is a draft, and amending it there is ordinary drafting, not a
violation. Immutability is also what separates a Decision Record from a **Design Note** — a Design Note is *meant*
to be updated as understanding improves.

See [0004](../../../../kb/bundles/morphir/morphir-scala/decisions/0004-decision-records-are-a-third-register.md) for
why this register exists.

---

## Where they live

Anywhere. A decision record is any concept with `type: Decision Record`; there is no bundle marker and no
configuration. In this repository they sit in
[`kb/bundles/morphir/morphir-scala/decisions/`](../../../../kb/bundles/morphir/morphir-scala/decisions/).

Ids come from the filename prefix — `0004-bridge-nothing.md` is decision `0004` — so the id and the file can never
disagree. **Ids are unique per bundle, not globally**; two bundles may each start at 0001.

### Prefixes

An id can have a prefix for its area, as in `UI-0002-local-web-host.md`. The id is then `UI-0002`, and each prefix counts on
its own, so `UI-0002` and `0002` are two records. The words after the id are for the reader. The root index of the bundle
registers each prefix with a text that says what it is for, for decisions and intents alike:

```yaml
record_prefixes:
  UI: Screens, components and their hosts
```

The checks report a prefix that is not registered. A new prefix is one line in the root index of the bundle. Register one
when several records of an area are easier to find together, and write the text so that an author can choose between the
prefixes. When work touches two areas, use the one whose behavior changes. Nothing reads a meaning from a prefix, so a wrong
choice breaks nothing, and [`kb record rekey`](./commands.md#record-rekey) can correct it.

Every command accepts an id in any letter case and without the zeros in front: `ui-2` is `UI-0002`.

### Giving a record a new id

`kb record rekey` gives one record a new id: for an area, or because two branches took the same number. The words of the file
name stay. It changes every reference to the record in `kb/bundles`, and writes only when each reference keeps its target and
no check reports more. The record lists the old id:

```yaml
former_ids: ["0036"]
```

Commits and issues still say `0036`, so a command that shows a record follows a former id and says what the id is now. A
command that changes a record refuses it, because the author can mean the record that has the number now. The command counts
a former id as taken, and gives it to no second record.

A new id is not a change of the decision, so it is correct for a decision record too, which is otherwise never edited.

## Frontmatter

```yaml
---
type: Decision Record          # required — this is what makes it a decision record
title: Bridge nothing between ZIO and Kyo
description: "One sentence, mirrored into the index."
state: Accepted                # Proposed | Accepted | Superseded | Withdrawn
decided: 2026-07-29            # YYYY-MM-DD
supersedes: ["0002"]           # optional
former_ids: ["0005"]           # ids that the record had before; `kb record rekey` writes it
superseded_by: /decisions/0009-some-slug.md  # required when state is Superseded
reason: "…"                    # required when state is Withdrawn
tags: [kyo, architecture]
status: deprecated             # OKF lifecycle; must be deprecated when superseded_by is set
---
```

`state` and `status` are different axes and both are checked. `state` is where the decision sits; `status` is OKF's
lifecycle (`draft`, `stable`, `deprecated`), which a consumer with no knowledge of this register reads. They meet at
supersession: a record with `superseded_by` must have `status: deprecated`, because OKF consumers follow
`superseded_by` only then.

`superseded_by` is a path to the successor record, as OKF v0.3 defines it: from the bundle root with a leading `/`, or
from the record's own directory without one. A bare id such as `"0009"` is accepted for one release, with a
`superseded-by-id` warning that gives the path to write.

`supersedes` stays a list of ids, because OKF does not define it. It accepts `4`, `0004` or the complete file name without
`.md`, such as `0004-some-slug`. With other words than those of the file, the entry names nothing.

## Commands

```bash
.claude/skills/kb/kb decision list                  # all records, grouped by state
.claude/skills/kb/kb decision list --in-force       # excludes Superseded and Withdrawn
.claude/skills/kb/kb decision list --state Accepted
.claude/skills/kb/kb decision list --bundle morphir-scala
.claude/skills/kb/kb decision list --json

.claude/skills/kb/kb decision show 0005             # id, file name without .md, or bare number
.claude/skills/kb/kb decision show 0005 --body
.claude/skills/kb/kb decision show 0005 --json
.claude/skills/kb/kb decision show 0001 --bundle morphir-scala
```

Ids are unique within a bundle, not across the knowledge base, so `0001` may name a record in more than one. When it
does, `show` lists the candidates and exits non-zero rather than picking one; `--bundle` narrows it. A command looks for a
record that has the id now in every bundle before it looks for one that had it.

There is no `kb decision new`. Use `kb add-concept`, which already handles the file, the frontmatter and the index
entry:

```bash
.claude/skills/kb/kb add-concept \
  --bundle morphir/morphir-scala \
  --path decisions/0011-some-decision.md \
  --type "Decision Record" \
  --title "Some decision" \
  --description "One sentence." \
  --section "Runtime and code model"
```

Then add `state`, `decided` and any supersession links by hand — `add-concept` writes OKF fields only.

## Shape of a record

A record opens with the title and the decision statement itself, stated plainly. If the decision is a table (which
stage takes a parameter, which option a policy picks), the table belongs in that opening, because the table *is*
the decision.

Right after the opening, before `## Why`, add a `## Summary` section:

1. One short paragraph giving the reasoning in brief.
2. A table with columns `Option`, `Outcome`, `Why`. `Outcome` is `Chosen` or `Rejected`. `Why` is one clause, not a
   restatement of the full argument. Every option named anywhere in the record's prose gets a row, including the
   chosen one.

The rest of the record follows as before: `## Why` argues the decision at full length, `## Consequences` states
what changed, `## Revisit when` gives the condition that reopens it.

`## Alternatives rejected` keeps its prose but gets one heading per alternative, `### <alternative>`, so a reader
can jump to one directly. The summary table already gives the one-line view, so the section itself needs no lead-in
paragraph before the first heading.

[0016](../../../../kb/bundles/morphir/morphir-scala/decisions/0016-the-markdown-parser-is-our-own.md) is the
worked example: a short decision statement, a `## Summary` with a three-row options table, then `## Why`, an
`## Alternatives rejected` section with one `###` heading per alternative, `## Consequences`, and `## Revisit
when`. [0015](../../../../kb/bundles/morphir/morphir-scala/decisions/0015-profile-branches-at-the-earliest-capable-stage.md)
shows the same shape where the opening decision statement is itself a table.

## Checks

Run as part of `kb check`. See [checks.md](./checks.md) for the full catalogue.

| Check | Severity | Means |
| ----- | -------- | ----- |
| `decision-no-id` | error | Filename does not start with an id |
| `decision-duplicate-id` | error | Two records in one bundle share an id |
| `decision-prefix-unregistered` | error | The root index does not register the prefix of the id |
| `record-prefix-invalid` | error | An entry of `record_prefixes` is not a prefix with a text |
| `decision-state-unknown` | error | `state` missing or not one of the four |
| `decision-superseded-no-successor` | error | `state: Superseded` with no `superseded_by` |
| `decision-superseded-unknown` | error | `superseded_by` names no record in the bundle |
| `superseded-by-not-deprecated` | error | `superseded_by` without `status: deprecated` |
| `decision-supersedes-unknown` | error | `supersedes` names no record in the bundle |
| `decision-withdrawn-no-reason` | error | `state: Withdrawn` with no `reason` |
| `decision-decided-missing` | warn | No valid `decided` date |
| `superseded-by-id` | warn | `superseded_by` is a bare id instead of a path |
| `decision-supersede-not-mutual` | warn | A supersedes B, but B does not name A in `superseded_by` — or B names A in `superseded_by` and A does not list B in `supersedes` |

The last one applies in any state of the record.

None of them run on a **mirrored** record. An ADR imported from an upstream repository keeps upstream's conventions —
`ADR-0001-…` for a filename, status and date in the body — and holding it to this register's schema would report four
errors per file that nobody here can fix. It still lists.

The mutuality check is the one that earns its keep, and it runs in both directions. One-way supersession is how a
chain silently breaks: the superseded record still reads as current to anyone who lands on it directly, and nothing
says otherwise.

## Superseding a record

There is no command for it — supersession is two edits and a new document, and doing it by hand keeps the reasoning
in the author's head where it belongs.

1. Write the new record, with `supersedes: ["NNNN"]`.
2. On the old record, set `state: Superseded`, `status: deprecated` and `superseded_by: /decisions/MMMM-slug.md`.
3. Leave the old record's body alone. Do not "fix" it to match the new conclusion — the stale reasoning is the
   artifact.
4. Run `kb check`; `decision-supersede-not-mutual` catches step 2 if you forget it.
