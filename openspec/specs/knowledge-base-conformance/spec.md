# knowledge-base-conformance Specification

## Purpose

Defines what the `kb` tooling writes and enforces for bundles under `kb/`. It sets the declared OKF version, the keys
that are recognized, how lifecycle fields are checked, and the form of `superseded_by` in the intent and decision
registers. The tooling is a producer-side linter, so it can be stricter than an OKF consumer. When it is stricter, its
messages say that the rule is repository policy, not an OKF requirement.

## Requirements

### Requirement: Declare OKF v0.3
New bundles SHALL declare `okf_version: "0.3"` in their root `index.md` unless the author names another version, and
every bundle under `kb/bundles` SHALL declare `"0.3"`.

#### Scenario: Scaffold a bundle
- **WHEN** an author runs `kb new-bundle` without a version option
- **THEN** the new root `index.md` has `okf_version: "0.3"`

#### Scenario: Scaffold an intent bundle
- **WHEN** an author runs `kb intent init`
- **THEN** the new root `index.md` has `okf_version: "0.3"`

#### Scenario: Existing bundles
- **WHEN** `kb check` runs on the repository
- **THEN** every bundle root declares `okf_version: "0.3"`

### Requirement: Recognize the v0.3 key set
The checker SHALL recognize every key that OKF v0.3 defines, including `superseded_by`, `usage_window` and the bundle
metadata key `license`. It SHALL also recognize the keys of the intent register, the decision register and the mirror
tooling. It SHALL report other keys at info level, and SHALL NOT report keys that start with `x-`. A bundle metadata key
in a concept counts as another key.

#### Scenario: superseded_by on a concept
- **WHEN** a concept has `status: deprecated` and `superseded_by: /new.md`
- **THEN** no unknown-key finding is reported

#### Scenario: Extension key
- **WHEN** a concept has `x-morphir-owner: team:kb`
- **THEN** no unknown-key finding is reported

#### Scenario: Unrecognized key
- **WHEN** a concept has `owner: someone`
- **THEN** an info finding says the key is in neither the OKF vocabulary nor the vocabulary of a profile

#### Scenario: Register key
- **WHEN** an intent has `state_since: 2026-07-28`
- **THEN** no unknown-key finding is reported

#### Scenario: Bundle metadata on a concept
- **WHEN** a concept has `license: MIT`
- **THEN** an info finding names the key `license`

### Requirement: Check stale_after as an instant
The checker SHALL parse the `stale_after` scalar exactly as written, quoted or not, as an instant. It SHALL accept a
date-only value as the start of that day in UTC, SHALL warn when `now >= stale_after`, and SHALL warn when the value is
malformed. `now` SHALL be the instant that `--now` names, else the start of the day in UTC that `--date` names, else
the current instant.

#### Scenario: Passed date-only value
- **WHEN** a concept has `stale_after: 2026-10-05` and the check runs with `--date 2026-12-01`
- **THEN** a `stale-after-passed` warning is reported

#### Scenario: Unquoted value without an offset
- **WHEN** a concept has the unquoted value `stale_after: 2026-09-23T10:00:00`
- **THEN** a `stale-after-malformed` warning is reported, and no `stale-after-passed` warning

#### Scenario: Exact boundary
- **WHEN** a concept has `stale_after: "2026-12-01T15:00:00Z"` and the check runs with `--now 2026-12-01T14:59:59Z`,
  then with `--now 2026-12-01T15:00:00Z`
- **THEN** the first run reports no `stale-after-passed` warning and the second run reports one

### Requirement: Keep register dates readable
The checker SHALL keep reading `created`, `state_since` and `decided` as `YYYY-MM-DD` dates, quoted or not, after the
`stale_after` change.

#### Scenario: Unquoted created date
- **WHEN** an intent has `created: 2026-07-28`
- **THEN** its created date is 2026-07-28

### Requirement: Reject frontmatter on log files
The checker SHALL report an error when a `log.md` file at any level has a frontmatter block.

#### Scenario: Log with frontmatter
- **WHEN** `kb/bundles/x/log.md` starts with a `---` frontmatter block
- **THEN** a `log-has-frontmatter` error is reported

### Requirement: Keep README and untyped-document rules as repository policy
The checker SHALL keep reporting a `README.md` inside a bundle and an authored `.md` file without frontmatter as
errors. Each message SHALL say that OKF consumers skip the file and that the rule is repository policy.

#### Scenario: README inside a bundle
- **WHEN** a bundle contains `README.md`
- **THEN** a `readme-in-bundle` error says OKF consumers skip it and points to `index.md` for bundle orientation

### Requirement: Register superseded_by holds a bundle path
In intent and decision records, `superseded_by` SHALL be a path to the successor record. When it is set, the record
SHALL have `status: deprecated`. The checker SHALL report an error when the path does not resolve to a record of the
same register. `kb check` SHALL require `status: deprecated` with `superseded_by` on every authored concept, and not only
on records.

#### Scenario: Path form
- **WHEN** an intent has `state: Superseded`, `status: deprecated` and `superseded_by: /0043-remove-the-classic-zio-based-morphir-library.md`
- **THEN** no superseded finding is reported

#### Scenario: Missing deprecated status
- **WHEN** an intent has `superseded_by` set and no `status`
- **THEN** `kb intent check` and `kb check` each report a `superseded-by-not-deprecated` error, which says that
  `superseded_by` has a meaning only with `status: deprecated`

#### Scenario: Path to a missing record
- **WHEN** `superseded_by` names a file that does not exist in the bundle
- **THEN** an unknown-successor error is reported

#### Scenario: Concept that is no record
- **WHEN** a concept of the type `Design Note` has `superseded_by: /new.md` and no `status`
- **THEN** `kb check` reports a `superseded-by-not-deprecated` error

### Requirement: Accept register ids for one release
For one release, the checker SHALL accept a bare record id in a register's `superseded_by` and report a warning that
gives the path to write. The tooling SHALL write the path form when it supersedes a record.

#### Scenario: Legacy id
- **WHEN** an intent has `superseded_by: 0043` and record 0043 exists
- **THEN** a `superseded-by-id` warning names `/0043-remove-the-classic-zio-based-morphir-library.md`, and the
  supersession is still checked against record 0043

#### Scenario: Tool writes a supersession
- **WHEN** the intent tooling marks record 0028 superseded by record 0043
- **THEN** record 0028 gets `status: deprecated` and `superseded_by` set to the path of record 0043

### Requirement: Link to the current OKF specification
The knowledge-base guidance SHALL name OKF v0.3 and link to the specification in `open-knowledge-format/open-knowledge-format`.

#### Scenario: Guidance links
- **WHEN** a reader opens `kb/AGENTS.md` or `kb/README.md`
- **THEN** the stated OKF version is v0.3 and the spec link points to the `open-knowledge-format/open-knowledge-format` repository

### Requirement: Check with the rules of the OKF library
`kb check` SHALL report, for the authored documents of every bundle, what the conformance rules and the advisory rules of
the OKF library report, under the names of the library. The one exception SHALL be `markdown-not-concept`, which the
repository's own `concept-no-frontmatter`, `concept-missing-type` and `readme-in-bundle` replace.

#### Scenario: Undated log section
- **WHEN** a bundle's `log.md` has the heading `## Last week`
- **THEN** `kb check` reports a `log-undated-section` error, and it exits with a non-zero code

#### Scenario: Footnote that names no source
- **WHEN** a concept cites `[^spec]`, defines that footnote, and has no `sources` entry with the id `spec`
- **THEN** `kb check` reports a `citation-unresolved` warning with the line of the citation

#### Scenario: File without frontmatter
- **WHEN** a bundle has `notes.md` without a frontmatter block
- **THEN** `kb check` reports a `concept-no-frontmatter` error and no `markdown-not-concept` finding

### Requirement: Apply the repository's severities
`kb check` SHALL report `link-broken`, `link-escapes-bundle`, `stray-markdown`, `superseded-by-not-deprecated` and
`frontmatter-duplicate-key` as errors. With `--allow-dangling`, it SHALL report `link-broken` as a warning. Every other
rule of the library SHALL keep its default severity.

#### Scenario: Broken link
- **WHEN** a concept links to `/missing.md`
- **THEN** `kb check` reports a `link-broken` error, and with `--allow-dangling` a `link-broken` warning

#### Scenario: Duplicate key
- **WHEN** a concept has the key `title` twice
- **THEN** `kb check` reports a `frontmatter-duplicate-key` error

### Requirement: Accept links to repository files
`kb check` SHALL NOT report a link from a bundle to a file or a directory that exists in the repository outside the
bundles. It SHALL report a link to a path that does not exist there as `link-broken`.

#### Scenario: Link to a style card
- **WHEN** a concept links by a relative path to the existing file `.agents/skills/kb/styles/altitude.md`
- **THEN** no link finding is reported

#### Scenario: Deleted file
- **WHEN** a concept links by a relative path to `docs/gone.md`, which does not exist
- **THEN** `kb check` reports a `link-broken` error

### Requirement: Hold mirrored documents to a smaller set of rules
For a document in the mirrored tree of a sync bundle, `kb check` SHALL report only `frontmatter-invalid`,
`frontmatter-duplicate-key`, `concept-missing-type`, `link-escapes-bundle`, `link-broken-upstream`,
`concept-not-indexed`, and the `source-*` provenance and `sync-*` findings. In that tree, `index.md` and `log.md` SHALL
be ordinary concepts.

#### Scenario: Mirrored record with the id of an authored one
- **WHEN** a mirror has the decision record `0001-theirs.md`, and the same bundle has the authored `0001-ours.md`
- **THEN** no `decision-duplicate-id` finding is reported, and `superseded_by: 0001` names the authored record only

#### Scenario: Mirrored index with frontmatter
- **WHEN** a mirrored `sources/docs/index.md` has frontmatter with a `type`
- **THEN** no `subindex-has-frontmatter` finding is reported, and the file must be listed in an index of the bundle

#### Scenario: Upstream status
- **WHEN** a mirrored document has `status: partial`
- **THEN** no `status-unknown` finding is reported

#### Scenario: Broken link in a mirrored document
- **WHEN** a mirrored document links to `../modules.md`, which does not exist
- **THEN** `kb check` reports a `link-broken-upstream` warning and no `link-broken` finding

#### Scenario: Site route in a mirrored document
- **WHEN** a mirrored document links to `/schemas/morphir-ir-v3.yaml` or to `../migration-guide/`
- **THEN** no link finding is reported

### Requirement: Keep the rules of the registers
`kb check` SHALL report the `decision-*` rules, and `kb intent check` the `intent-*` rules, with the names, the
severities and the conditions that they had before the checks used the library. A mirrored record SHALL NOT be held to the
rules of a register. The requirement "Change three rules of the registers" has the exceptions.

#### Scenario: Withdrawn without a reason
- **WHEN** a decision record has `state: Withdrawn` and no `reason`
- **THEN** `kb check` reports a `decision-withdrawn-no-reason` error

#### Scenario: Stale intent
- **WHEN** an intent has `state: InProgress` and `state_since: 2026-07-28`, the threshold is 60 days, and
  `kb intent check` runs with `--date 2026-12-02`
- **THEN** an `intent-stale` warning is reported

#### Scenario: Released without a capability
- **WHEN** an intent of the kind `feature` has `state: Released` and no `capability`
- **THEN** `kb intent check` reports an `intent-released-no-capability` error

### Requirement: Change three rules of the registers
`decision-supersede-not-mutual` SHALL apply to a record in any state, and not only in the state `Superseded`.
`decision-supersedes-unknown` SHALL also apply to an entry that has the number of a record and other words than its file
name. `kb intent check` SHALL report an `intent-duplicate-id` warning on each intent that shares its id with another one.

#### Scenario: One-way supersession of an accepted record
- **WHEN** the decision `0001` has `state: Accepted`, `status: deprecated` and a `superseded_by` that names `0002`, and
  `0002` has no `supersedes`
- **THEN** `kb check` reports a `decision-supersede-not-mutual` warning

#### Scenario: Correct number with other words
- **WHEN** a decision has `supersedes: [0001-use-json]`, and the record `0001` is `0001-use-csv.md`
- **THEN** `kb check` reports a `decision-supersedes-unknown` error

#### Scenario: Two intents with one id
- **WHEN** the intent bundle has `0035-github-flavored-markdown-profile.md` and
  `0035-local-web-host-and-github-connection-settings.md`
- **THEN** `kb intent check` reports an `intent-duplicate-id` warning on each of them

### Requirement: Accept only registered id prefixes
The root `index.md` of a bundle SHALL register the prefixes of its record ids in the key `record_prefixes`, for the
decisions and the intents of that bundle. `kb check` SHALL report a `decision-prefix-unregistered` error, and
`kb intent check` an `intent-prefix-unregistered` error, for a record whose prefix is not registered. Both SHALL report a
`record-prefix-invalid` error on the index for an entry that is not a prefix with a text. A record whose id is
only a number SHALL stay valid.

#### Scenario: Registered prefix
- **WHEN** a bundle has `record_prefixes: {UI: Screens and components}` and the decision `UI-0001-local-web-host.md`
- **THEN** `kb check` reports no finding about the id

#### Scenario: Misspelled prefix
- **WHEN** the same bundle has the decision `GUI-0001-local-web-host.md`
- **THEN** `kb check` reports a `decision-prefix-unregistered` error, which names `GUI`, the index and the prefixes that
  are registered there

#### Scenario: Bundle without prefixes
- **WHEN** a bundle has no `record_prefixes`, and its decisions are `0001-a.md` and `0002-b.md`
- **THEN** `kb check` reports no finding about the ids

#### Scenario: Prefix in lower case
- **WHEN** a root index has `record_prefixes: {ui: Screens}`
- **THEN** `kb check` reports a `record-prefix-invalid` error on that index, which names `ui`

### Requirement: Check the intents of every intent bundle
`kb intent check` SHALL check each bundle whose root index has `intent: true`, as a boolean or as text in any letter case,
and SHALL report findings about those bundles only. It SHALL fail with the advice to run `kb intent init` when there is
none. A state SHALL be known without letter case, hyphens and spaces.

#### Scenario: No intent bundle
- **WHEN** no root index has `intent: true`
- **THEN** `kb intent check` exits with a non-zero code, and the message names `kb intent init`

#### Scenario: Two intent bundles
- **WHEN** two bundles have `intent: true`, and each has an intent without `kind`
- **THEN** `kb intent check` reports two `intent-kind-missing` errors

#### Scenario: State with a hyphen
- **WHEN** an intent has `state: in-progress`
- **THEN** no `intent-state-missing` finding is reported

### Requirement: Repair index entries that the check reports
`kb refresh markdown --add-missing` SHALL leave no `concept-not-indexed` and no `index-description-drift` finding for the
authored concepts of a bundle. An entry SHALL be an item of a bullet list that starts with a link, which can be relative.

#### Scenario: Link in prose
- **WHEN** an index names `/orders.md` only in a sentence, and `kb refresh markdown --add-missing` runs
- **THEN** the index gets an entry for `/orders.md`, and `kb check` reports no `concept-not-indexed` finding

#### Scenario: Relative entry
- **WHEN** an index has the entry `* [Orders](orders.md) - Old text`, and the description of the concept is `New text`
- **THEN** `kb refresh markdown` changes the text to `New text` and keeps the link

### Requirement: Keep the report format
With `--json`, the check commands SHALL write one object with the counts `errors`, `warnings` and `infos`, and the list
`findings`. Each finding SHALL have `severity` (`error`, `warn` or `info`), `check`, `path` from the repository root,
`line` or null, `message`, and `hint` or null. A check command SHALL exit with a non-zero code when there is an error,
or when there is a warning and `--strict` is given.

#### Scenario: JSON finding
- **WHEN** `kb check --json` reports a broken link on line 12 of `kb/bundles/demo/a.md`
- **THEN** the finding has the `check` `link-broken`, the `path` `kb/bundles/demo/a.md` and the `line` 12

#### Scenario: Strict
- **WHEN** the only finding is a warning
- **THEN** `kb check` exits with 0, and `kb check --strict` exits with a non-zero code

### Requirement: Turn off the checks against checkouts
With `--no-provenance`, `kb check` SHALL NOT compare sources or mirrors with a checkout. It SHALL still compare a mirror
with its lock file.

#### Scenario: Changed mirror without provenance
- **WHEN** a mirrored file is not the one in the lock file, and `kb check --no-provenance` runs
- **THEN** the `sync-*` finding about that file is reported, and no finding about a checkout

### Requirement: Read relative options from the repository root
The kb launcher SHALL work from any working directory. A relative path in an option SHALL start at the repository root.

#### Scenario: Report file
- **WHEN** an author runs `kb check --out .dev/report.txt` from the directory `docs`
- **THEN** the report is written to `.dev/report.txt` at the repository root
