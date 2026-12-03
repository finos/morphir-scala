# okf-consumption Specification

## Purpose

Defines how the morphir-scala OKF library reads an Open Knowledge Format bundle as a v0.3 consumer. It covers which
files are concepts, how frontmatter values are interpreted, how bodies are parsed, and which inputs it tolerates or
reports instead of rejecting.

Running example: a bundle has `index.md` with no frontmatter, `orders.md` with `type: Table` and `tags: sales`,
`README.md` with no frontmatter, `diagram.png`, and `.drafts/x.md`. The library reads one concept, `orders.md`, with
tags `[sales]`. It reports `README.md` as a skipped document and `diagram.png` as an asset. It ignores `.drafts/`. It
reports no declared OKF version and no failure.

## Requirements

### Requirement: Read a bundle without a root index or declared version
The system SHALL read a bundle that has no root `index.md`, or whose root `index.md` has no `okf_version`, and SHALL
report the declared version as absent instead of failing.

#### Scenario: No root index
- **WHEN** a bundle has concept files but no `index.md` at its root
- **THEN** reading succeeds, the root index is absent, and every concept is present

#### Scenario: Root index without okf_version
- **WHEN** the root `index.md` has frontmatter with `title` but no `okf_version`
- **THEN** reading succeeds and the declared version is absent

#### Scenario: Version the library does not know
- **WHEN** the root `index.md` declares `okf_version: "0.9"`
- **THEN** reading succeeds and the declared version is `0.9`

### Requirement: Expose bundle metadata from the root index
The system SHALL expose `okf_version`, `title`, `description` and `license` from the frontmatter of the bundle-root
`index.md` as bundle metadata.

#### Scenario: All bundle metadata keys present
- **WHEN** the root `index.md` declares `okf_version: "0.3"`, a `title`, a `description` and `license: CC-BY-4.0`
- **THEN** the bundle reports each of the four values

### Requirement: Classify concepts by type
The system SHALL treat a `.md` file as a concept only when its name is not reserved and its frontmatter has a
non-empty `type`. Other `.md` files SHALL be reported as skipped documents, not as concepts and not as failures.

#### Scenario: Untyped README
- **WHEN** a bundle contains `README.md` with no frontmatter
- **THEN** it is reported as a skipped document and is not a concept

#### Scenario: Frontmatter without type
- **WHEN** a `.md` file has frontmatter with `title` but no `type`
- **THEN** it is reported as a skipped document

#### Scenario: Empty type
- **WHEN** a `.md` file has `type: ""`
- **THEN** it is reported as a skipped document

### Requirement: Never treat reserved files as concepts
The system SHALL NOT treat `index.md` or `log.md` as a concept at any level, whatever frontmatter it has.

#### Scenario: Typed log file
- **WHEN** `guides/log.md` has frontmatter with `type: Playbook`
- **THEN** it is classified as a log, not as a concept

### Requirement: Exclude dot-paths and classify assets
The system SHALL exclude every file under a path segment that starts with `.`, and SHALL report a file whose name does
not end in `.md` as an asset.

#### Scenario: Hidden directory
- **WHEN** a bundle contains `.drafts/x.md` with `type: Playbook`
- **THEN** it is not a concept, not a skipped document, and not an asset

#### Scenario: Image file
- **WHEN** a bundle contains `images/diagram.png`
- **THEN** it is reported as an asset

### Requirement: Accept unknown keys at any level
The system SHALL NOT fail on a frontmatter key that it does not define, at the top level or inside a defined mapping,
and SHALL keep such keys available to callers.

#### Scenario: Extension key at the top level
- **WHEN** a concept has `x-acme-owner: team:data`
- **THEN** reading succeeds and the key and value are available from the concept

#### Scenario: Unknown key inside a sources entry
- **WHEN** a `sources` entry has `resource`, `title` and `x-acme-score: 3`
- **THEN** reading succeeds and the entry has its `resource` and `title`

### Requirement: Read absent, empty and single-item values leniently
The system SHALL read a null value, an empty string and an empty list as an absent key. Where a field is a list, it
SHALL read one scalar or one mapping as a list with one item, and SHALL NOT split a scalar at commas.

#### Scenario: Scalar tags
- **WHEN** a concept has `tags: sales, finance`
- **THEN** its tags are the one tag `sales, finance`

#### Scenario: Null description
- **WHEN** a concept has `description:` with no value
- **THEN** its description is absent

#### Scenario: One sources mapping
- **WHEN** `sources` is one mapping, not a list
- **THEN** the concept has one source

### Requirement: Ignore family entries without their required key
The system SHALL ignore a `sources` entry that has no `resource`, keep the other entries, and report the ignored entry
as a warning on the concept.

#### Scenario: One bad source among good ones
- **WHEN** `sources` has two entries and only the second has `resource`
- **THEN** the concept has one source and one warning

### Requirement: Keep values outside a vocabulary
The system SHALL keep a `status` value that is not `draft`, `stable` or `deprecated`, SHALL NOT read it as `stable`,
and SHALL read an absent `status` as `stable`.

#### Scenario: Unknown status
- **WHEN** a concept has `status: partial`
- **THEN** its raw status is `partial` and it is not current

#### Scenario: Absent status
- **WHEN** a concept has no `status`
- **THEN** its status is `stable` and it is current

### Requirement: Read superseded_by as a path
The system SHALL read `superseded_by` as one path, and SHALL resolve it like any path field. A value that starts with
`/` resolves from the bundle root. Any other value resolves from the directory of its file.

#### Scenario: Deprecated concept with a replacement
- **WHEN** `metrics/margin.md` has `status: deprecated` and `superseded_by: gross-margin.md`
- **THEN** the replacement resolves to `/metrics/gross-margin.md`

#### Scenario: Bundle-rooted replacement
- **WHEN** a concept has `superseded_by: /metrics/gross-margin.md`
- **THEN** the replacement resolves to `/metrics/gross-margin.md`

### Requirement: Report how a path field resolved
Resolving a path field SHALL give a typed result: in the bundle, through the root fallback, escaping the bundle root, or
external. The root fallback SHALL apply only when the bundle declares `okf_version` 0.2 or earlier, or declares none,
and the value has no leading `/` and does not exist from its file's directory but does exist from the bundle root
(§12.1).

#### Scenario: Fallback in a v0.2 bundle
- **WHEN** a bundle declares `okf_version: "0.2"`, `guides/a.md` has `superseded_by: metrics/new.md`, and only
  `/metrics/new.md` exists
- **THEN** the result is the root fallback to `/metrics/new.md`

#### Scenario: Bundle without a declared version
- **WHEN** the same files are in a bundle that declares no `okf_version`
- **THEN** the result is the root fallback to `/metrics/new.md`

#### Scenario: No fallback in a v0.3 bundle
- **WHEN** the same files are in a bundle that declares `okf_version: "0.3"`
- **THEN** the result is in the bundle at `/guides/metrics/new.md`, which does not exist

### Requirement: Read stale_after as an instant
The system SHALL read `stale_after` as an instant. A date-only value SHALL mean the start of that day in UTC, and a
date-time without an offset SHALL be malformed. A malformed value SHALL be kept and SHALL never count as fresh.

#### Scenario: Date-only value
- **WHEN** a concept has `stale_after: 2026-09-23`
- **THEN** it is stale at and after `2026-09-23T00:00:00Z`

#### Scenario: Quoted date-time with offset
- **WHEN** a concept has `stale_after: "2026-09-23T12:00:00+02:00"`
- **THEN** it is stale at and after `2026-09-23T10:00:00Z`

#### Scenario: Malformed value
- **WHEN** a concept has `stale_after: next quarter`
- **THEN** the raw value is kept, it is reported as malformed, and it is not fresh

### Requirement: Parse concept bodies in the OKF dialect
The system SHALL parse a concept body as CommonMark with GFM tables and `[^label]` footnotes, and SHALL NOT enable
any other Markdown extension.

#### Scenario: Table in a body
- **WHEN** a concept body holds a header row, a delimiter row and one data row of pipe-separated cells
- **THEN** the body holds one table with one data row

#### Scenario: Footnote in a body
- **WHEN** a concept body holds `Grew[^q3].` and `[^q3]: Report.`
- **THEN** the body holds a footnote reference and a footnote definition with label `q3`

#### Scenario: Strikethrough stays text
- **WHEN** a concept body holds `~~old~~`
- **THEN** the body holds the text `~~old~~` and no strikethrough node

### Requirement: Expose citations
The system SHALL list, for each concept, every footnote reference in its body, in source order, with its label as
written, its line, and the first `sources` entry whose `id` equals that label exactly (case-sensitive), when one exists.
The cited sources SHALL be the distinct matched entries in order of first reference. A reference that matches no
source SHALL NOT cause a failure.

#### Scenario: Footnote names a source
- **WHEN** a concept has a `sources` entry with `id: q3-report` and its body references `[^q3-report]` twice
- **THEN** it has two citations paired with that entry, and its cited sources hold the entry once

#### Scenario: Ordinary footnote
- **WHEN** a concept body references `[^aside]` and no `sources` entry has `id: aside`
- **THEN** it has one citation without a source, its cited sources are empty, and reading succeeds

#### Scenario: Case is significant
- **WHEN** a concept has `sources` entries with `id: Q3` and `id: q3`, and the body references `[^q3]`
- **THEN** the citation is paired with the `q3` entry

### Requirement: Report frontmatter that is not a YAML mapping
Reading one document SHALL fail when its frontmatter block does not parse as a YAML mapping, and the failure SHALL name
the document. Reading a bundle SHALL NOT fail for that reason: it SHALL keep each such document as an invalid document
with its path and error, and SHALL read the other documents as usual.

#### Scenario: Frontmatter is a list
- **WHEN** a caller reads one `.md` file whose frontmatter block is `- a` and `- b`
- **THEN** reading fails with an invalid-frontmatter error that names the file

#### Scenario: One bad document in a bundle
- **WHEN** a bundle holds `notes.md` with list-valued frontmatter and `orders.md` with `type: Table`
- **THEN** reading the bundle succeeds, `notes.md` is an invalid document with its error, and `orders.md` is a concept

### Requirement: Give the text of any frontmatter key as written
A concept SHALL give the texts of a frontmatter key by name, whether OKF defines the key or not: one text for a scalar,
and one for each scalar of a list. Each text SHALL be what the author wrote, without quotes and without a type
conversion. A null value, an empty text and an absent key SHALL give no text.

#### Scenario: Unquoted date
- **WHEN** a concept has `created: 2026-07-28`
- **THEN** the key `created` gives the one text `2026-07-28`

#### Scenario: List of numbers
- **WHEN** a concept has `supersedes: [0002, 3]`
- **THEN** the key `supersedes` gives the texts `0002` and `3`

#### Scenario: Absent key
- **WHEN** a concept has no key `reason`
- **THEN** the key `reason` gives no text
