# okf-validation Specification

## Purpose

Defines how the OKF library validates a set of OKF bundles. It covers findings and their order, rules, rule sets and
profiles, the built-in OKF v0.3 conformance and advisory rule sets, configuration, reports and the clock. Rule names,
finding subjects and pass/fail rules match moonrockz/mission-control's OKF validation capability, so findings from the
two implementations can be compared name for name.

## Requirements

### Requirement: Report typed findings
The system SHALL report each result as a finding with a severity (error, warning or information), a rule name, a
subject, an optional line, a message and an optional hint. A subject SHALL be one of: a document of a bundle, a stray
file, a profile, a rule pack, or the validation configuration.

#### Scenario: Missing type
- **WHEN** `/tables/orders.md` in bundle `acme` has frontmatter with no `type`, and the advisory rule set runs
- **THEN** a `markdown-not-concept` warning has the subject document `acme` `/tables/orders.md`

### Requirement: Order findings deterministically
The system SHALL sort findings by severity, then by subject, then by line, then by rule name, then by message. Subjects
are ordered as follows:
- the validation configuration
- rule packs, by path
- profiles, by name
- documents, by bundle label and then path
- stray files, by path

#### Scenario: Same input, same order
- **WHEN** a caller validates the same knowledge twice with the same rule sets and clock
- **THEN** both reports hold equal findings in the same order

### Requirement: Rule names are kebab case
The system SHALL accept a rule name only when it is not empty and is in kebab case.

#### Scenario: Invalid rule name
- **WHEN** a caller builds a rule named `Not Kebab`
- **THEN** construction fails with an error that names the value

### Requirement: Rules are pure functions over a context
A rule SHALL be a name, a default severity and a function from a validation context to issues. The context SHALL give
the knowledge, the link graph, the current instant, the known vocabulary and the active options. A rule SHALL NOT
need any other effect.

#### Scenario: Custom rule
- **WHEN** a caller adds a rule set with a rule `decision-no-id` that reports each concept of type `Decision` without
  an `id` key
- **THEN** the report holds its findings together with the built-in findings

### Requirement: Isolate failing rules and profiles
The system SHALL turn an exception that a rule throws into a `rule-failed` error that names the rule, and SHALL
continue with the other rules. It SHALL report a profile whose definitions fail or break a value rule as a
`profile-invalid` error, SHALL use none of that profile's definitions that fail, and SHALL keep the other profiles.

#### Scenario: Rule throws
- **WHEN** one rule of two throws an exception
- **THEN** the report holds a `rule-failed` error for it and the findings of the other rule

#### Scenario: Profile severity for an invalid name
- **WHEN** a profile gives a severity for the rule name `Not Kebab`
- **THEN** the report holds a `profile-invalid` error with that profile as subject

#### Scenario: Asset classifier throws while loading
- **WHEN** one profile's asset classifier throws for `diagrams/a.md`, a second profile classifies `diagrams/b.md` as an
  asset, and the bundle is loaded and validated
- **THEN** `diagrams/a.md` is classified without the failing profile, `diagrams/b.md` is an asset, the other documents
  load, and the report holds one `profile-invalid` error for the first profile

### Requirement: Compose profiles
The system SHALL apply profiles in the order the caller gives. A profile SHALL be able to give a name, vocabulary
keys, bundle configuration keys, asset classification, extra graph relations, rule sets and rule severities, each
optional. When two profiles define one vocabulary key differently, the system SHALL report the conflict and SHALL NOT
pick one silently.

#### Scenario: Vocabulary from a profile
- **WHEN** a profile defines the key `owner` and a concept has `owner: data`
- **THEN** the report holds no `frontmatter-unknown-key` finding for `owner`

#### Scenario: Conflicting keys
- **WHEN** two profiles define `owner` with different descriptions
- **THEN** the report holds a `profile-conflict` error that names both profiles and the key

### Requirement: Ship OKF v0.3 conformance rules
The system SHALL ship an OKF v0.3 conformance rule set. It SHALL report an error for:
- a frontmatter block in any `.md` file that is not a YAML mapping (`frontmatter-invalid`)
- a sub-index with frontmatter (`subindex-has-frontmatter`)
- a `log.md` with frontmatter (`log-has-frontmatter`)
- a `log.md` section heading that is not a real `YYYY-MM-DD` date (`log-undated-section`)

It SHALL NOT report a missing `type`, unknown keys, unknown types, broken links or a missing `index.md`.

#### Scenario: README without frontmatter
- **WHEN** a bundle holds `README.md` without frontmatter and valid concepts
- **THEN** the conformance rule set reports no error

#### Scenario: Invalid log date
- **WHEN** a `log.md` has the section `## 2026-02-30`
- **THEN** the conformance rule set reports a `log-undated-section` error with that line

#### Scenario: Malformed frontmatter next to valid concepts
- **WHEN** a bundle holds `notes.md` with list-valued frontmatter and `orders.md` with `type: Table` and no `title`, and
  both rule sets run
- **THEN** the report holds a `frontmatter-invalid` error for `notes.md` and a `concept-missing-title` warning for
  `orders.md`

### Requirement: Match mission-control's conformance scope
The conformance rule set SHALL hold exactly the four rules above, as mission-control v0.3.0 does. It SHALL NOT check
the section structure of an index body (§8). The module documentation SHALL name this gap.

#### Scenario: Prose-only root index
- **WHEN** a root `index.md` has valid frontmatter and a body of prose with no headed sections
- **THEN** the conformance rule set reports no error for it

### Requirement: Accept the upstream sample bundles
The OKF v0.3 conformance rule set SHALL report no error on the four sample bundles (`acme_retail`, `ga4`,
`crypto_bitcoin`, `stackoverflow`) of open-knowledge-format/open-knowledge-format at commit `527e81af`.

#### Scenario: Sample bundles
- **WHEN** the vendored sample bundles are loaded and validated with the conformance rule set
- **THEN** the report has no error

### Requirement: Ship advisory document rules
The system SHALL ship an advisory rule set. Each rule in it SHALL have a default severity that the caller can change.
For documents, the set SHALL hold:
- `markdown-not-concept`, `concept-missing-title`, `concept-missing-description`
- `status-unknown`, `stale-after-passed`, `stale-after-malformed`, `superseded-by-not-deprecated`
- `duplicate-title`, `frontmatter-unknown-key`

#### Scenario: Missing title
- **WHEN** a concept has `type` and no `title`, and the advisory rule set runs
- **THEN** it reports one `concept-missing-title` finding for that concept

#### Scenario: Superseded but not deprecated
- **WHEN** a concept has `status: stable` and `superseded_by: /new.md`
- **THEN** the advisory rule set reports a `superseded-by-not-deprecated` warning

### Requirement: Ship advisory link and source rules
For links and sources, the advisory rule set SHALL hold `link-broken`, `link-escapes-bundle`,
`path-field-v02-fallback`, `citation-unresolved`, `source-incomplete` and `source-duplicate-id`.

#### Scenario: Broken link
- **WHEN** a concept links to `/missing.md` and no document has that path
- **THEN** the advisory rule set reports a `link-broken` finding on the line of the link

#### Scenario: v0.2 path fallback
- **WHEN** a bundle declares `okf_version: "0.2"`, `guides/a.md` has `superseded_by: metrics/new.md`, and only
  `/metrics/new.md` exists
- **THEN** the advisory rule set reports a `path-field-v02-fallback` finding for `guides/a.md` that names
  `/metrics/new.md`

#### Scenario: Footnote that names no source
- **WHEN** a concept body references the defined footnote `[^q3]` twice, and its `sources` have no entry with `id: q3`
- **THEN** the advisory rule set reports one `citation-unresolved` warning, on the line of the first reference

#### Scenario: Footnote that names a source
- **WHEN** a concept body references `[^q3]` and its `sources` have an entry with `id: q3`
- **THEN** no `citation-unresolved` finding is reported

#### Scenario: Undefined footnote label
- **WHEN** a concept body has `[^q4]` and no footnote definition `[^q4]:`
- **THEN** `[^q4]` is text, not a footnote reference, and no `citation-unresolved` finding is reported

### Requirement: Ship advisory bundle rules
For bundles, the advisory rule set SHALL hold `concept-not-indexed`, `index-description-drift`, `license-invalid`,
`okf-version-unknown`, `log-not-newest-first` and `stray-markdown`.

#### Scenario: Concept not in its index
- **WHEN** a bundle has an `index.md`, and no index of the bundle lists `orders.md`
- **THEN** the advisory rule set reports a `concept-not-indexed` finding for `orders.md`

#### Scenario: Version the library does not know
- **WHEN** the root `index.md` declares `okf_version: "0.9"`
- **THEN** the advisory rule set reports an `okf-version-unknown` information finding

### Requirement: Configure severities and disabled rules
The system SHALL let a caller override the severity of a rule by name and turn a rule off by name. It SHALL report a
`validation-config-unknown-rule` warning for a configured name that no active rule defines. The caller SHALL be able
to configure that rule, and `profile-invalid`, like any other rule.

#### Scenario: Turn off a rule
- **WHEN** a caller turns off `duplicate-title`
- **THEN** the report holds no `duplicate-title` finding

#### Scenario: Misspelled rule name
- **WHEN** a caller turns off `link-broke`
- **THEN** the report holds a `validation-config-unknown-rule` warning that names `link-broke`

### Requirement: Summarize, restrict and merge reports
A report SHALL count findings by severity and SHALL say whether it fails. Any error fails it. A warning fails it only
in strict mode. Restricting a report to a set of documents SHALL keep the findings for those documents and every
finding whose subject is not a bundle document. Merging reports SHALL keep the finding order.

#### Scenario: Strict mode
- **WHEN** a report has warnings and no errors
- **THEN** it does not fail in normal mode and it fails in strict mode

#### Scenario: Restricted report
- **WHEN** a report has an error for `/a.md`, a warning for `/b.md` and a configuration warning, and is restricted to
  `/b.md`
- **THEN** the restricted report has two warnings and no error

### Requirement: Take the time from the clock effect
The system SHALL read the current instant once per validation from Kyo's clock effect, and SHALL also offer a
validation at a given instant that needs no effect.

#### Scenario: Fixed instant
- **WHEN** a caller validates at `2026-10-23T00:00:00Z` and a concept has `stale_after: 2026-10-01`
- **THEN** the report holds a `stale-after-passed` finding

#### Scenario: Controlled clock
- **WHEN** a test validates under a Kyo clock fixed at `2026-09-01T00:00:00Z` and the same concept is read
- **THEN** the report holds no `stale-after-passed` finding

### Requirement: Report duplicate frontmatter keys
The advisory rule set SHALL hold `frontmatter-duplicate-key`, a warning. It SHALL report each key that a frontmatter
mapping of a readable document has more than one time, at any level. The finding SHALL name the key, and for a top-level
key it SHALL have the line of the last one, whose value counts. Nothing else about how the document is read SHALL change.

#### Scenario: Title given twice
- **WHEN** a concept has `title: A` on line 3 and `title: B` on line 5
- **THEN** the advisory rule set reports one `frontmatter-duplicate-key` warning for `title` on line 5, and the title of
  the concept is `B`

#### Scenario: Duplicate in a source
- **WHEN** an entry of `sources` has the key `resource` twice
- **THEN** the advisory rule set reports one `frontmatter-duplicate-key` warning that names `resource`

#### Scenario: Same key in two entries
- **WHEN** two entries of `sources` each have one `resource`
- **THEN** no `frontmatter-duplicate-key` finding is reported

### Requirement: Give the profiles of a plan
A rule plan SHALL give the profiles that its layers contribute, so that a caller can load bundles and build a graph as the
validation with that plan does.

#### Scenario: Profile of a bundle layer
- **WHEN** the policy layer has the profile `a`, and the layer of the bundle `acme` has the profile `b`
- **THEN** the plan gives `a` and `b`
