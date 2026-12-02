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
metadata key `license`. It SHALL report other keys at info level, naming OKF v0.3, and SHALL NOT report keys that start with `x-`.

#### Scenario: superseded_by on a concept
- **WHEN** a concept has `status: deprecated` and `superseded_by: /new.md`
- **THEN** no unknown-key finding is reported

#### Scenario: Extension key
- **WHEN** a concept has `x-morphir-owner: team:kb`
- **THEN** no unknown-key finding is reported

#### Scenario: Unrecognized key
- **WHEN** a concept has `owner: someone`
- **THEN** an info finding says the key is recognized by neither OKF v0.3 nor this tooling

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
same register.

#### Scenario: Path form
- **WHEN** an intent has `state: Superseded`, `status: deprecated` and `superseded_by: /0043-remove-the-classic-zio-based-morphir-library.md`
- **THEN** no superseded finding is reported

#### Scenario: Missing deprecated status
- **WHEN** an intent has `superseded_by` set and no `status`
- **THEN** an error says that OKF consumers read `superseded_by` only with `status: deprecated`

#### Scenario: Path to a missing record
- **WHEN** `superseded_by` names a file that does not exist in the bundle
- **THEN** an unknown-successor error is reported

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
