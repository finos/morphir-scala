# okf-rule-packs Specification

## Purpose

Lets users define OKF validation rules as data, in YAML rule packs, without Scala code. Packs merge in layers, and a
more specific layer can only make the rules stricter unless the policy root allows more. The pack format and its
behavior match moonrockz/mission-control v0.3.0, so one pack runs on both implementations. The library does no I/O:
the caller supplies pack text and fixture files.

```yaml
pack: team-decisions
vocabulary:
  - { key: owner, description: The team that owns the decision }
rules:
  - name: decision-needs-owner
    severity: error
    select: { type: Decision }
    require: { fields: [owner, status] }
  - name: unique-decision-titles
    select: { type: Decision }
    unique: title
tests:
  - fixture: fixtures/missing-owner
    expect:
      - { rule: decision-needs-owner, path: /decisions/0001.md }
```

## Requirements

### Requirement: Parse rule packs
The system SHALL parse the YAML text of a pack into a pack value with a name, vocabulary keys, rules and test cases.
When the text breaks a rule of the format, parsing SHALL fail with a typed error that names the broken rule and the
line.

#### Scenario: Valid pack
- **WHEN** a caller parses the example pack of this capability
- **THEN** the pack has the name `team-decisions`, one vocabulary key, two rules and one test case

#### Scenario: Unknown key in a rule
- **WHEN** a rule has the key `requires` instead of `require`
- **THEN** parsing fails with an error that names `requires` and its line

#### Scenario: Unknown key in a multiline flow mapping
- **WHEN** a rule is written as a flow mapping over four lines, and its third line holds `requires: { fields: [a] }`
- **THEN** parsing fails with an error that names `requires` and that third line

### Requirement: Check rule names in packs
The system SHALL accept a pack rule name only when it is not empty, is in kebab case, and is not used by another rule
of the same pack.

#### Scenario: Duplicate name
- **WHEN** a pack defines `decision-needs-owner` twice
- **THEN** parsing fails with an error that names the rule and the line of the second definition

### Requirement: Default rule severity
The system SHALL accept the severities `error`, `warn` and `info`, and SHALL use `warn` when a rule gives none.

#### Scenario: No severity
- **WHEN** a pack rule has no `severity` key
- **THEN** the rule's severity is warning

### Requirement: Select documents
The system SHALL select documents for a rule with the keys `type`, `status`, `tag` and `bundle`, and SHALL match every
other selector key as a frontmatter field. A document SHALL match only when it matches every key. A rule without a
selector SHALL apply to every concept.

#### Scenario: Two keys
- **WHEN** a rule has `select: { type: Decision, status: accepted }`
- **THEN** it applies only to concepts of type `Decision` with status `accepted`

### Requirement: Exactly one check per rule
The system SHALL accept exactly one check per rule, from `require`, `field` with `one-of`, `links`, `unique` and
`section`. A rule with no check or with more than one SHALL fail parsing with an error that names the rule.

#### Scenario: Two checks
- **WHEN** a rule has both `require` and `unique`
- **THEN** parsing fails with an error that names the rule

### Requirement: Required fields check
For `require: { fields: [...] }`, the system SHALL report one finding for each listed field that a selected document
lacks or has empty.

#### Scenario: Missing owner
- **WHEN** a selected decision has `status` and no `owner`
- **THEN** the rule reports one finding that names `owner`

### Requirement: Allowed values check
For `field` with `one-of`, the system SHALL report one finding for each value of the field, in a selected document,
that is not in the list, comparing without letter case. A list-valued field SHALL be checked value by value.

#### Scenario: Value outside the list
- **WHEN** `field: status` has `one-of: [proposed, accepted]` and a selected decision has `status: rejected`
- **THEN** the rule reports a finding that names `rejected` and the allowed values

#### Scenario: Two bad values in a list
- **WHEN** `field: tags` has `one-of: [a, b]` and a selected concept has `tags: [a, x, y]`
- **THEN** the rule reports two findings for that concept, one for `x` and one for `y`

### Requirement: Required links check
For `links: { to: SELECTOR, min: N, max: M }`, the system SHALL count, for each selected document, the distinct
documents that match the target selector and that the document links to in the graph. It SHALL report a count below
`min` or above `max`. `min` SHALL default to 1, and `max` SHALL default to no limit.

#### Scenario: Decision without an intent
- **WHEN** a rule has `links: { to: { type: Intent } }` and a selected decision links to no intent
- **THEN** the rule reports a finding for that decision

### Requirement: Unique values check
For `unique: FIELD`, the system SHALL report each selected document that shares its value of the field with another
selected document, comparing without letter case, and SHALL name the other documents.

#### Scenario: Shared title
- **WHEN** two selected decisions have the title `Use YAML`
- **THEN** the rule reports one finding for each, and each names the other

### Requirement: Required section check
For `section: HEADING`, the system SHALL report each selected document whose body has no heading with that text.

#### Scenario: Missing section
- **WHEN** a rule has `section: Consequences` and a selected decision has no `Consequences` heading
- **THEN** the rule reports a finding for that decision

### Requirement: Run a pack as a profile
The system SHALL turn a parsed pack into a profile with the pack's name, its vocabulary keys and one rule set of its
rules. Findings about the pack itself SHALL have the pack, with its path, as subject.

#### Scenario: Pack vocabulary is known
- **WHEN** a pack defines the vocabulary key `owner` and a caller validates with that pack
- **THEN** the report holds no `frontmatter-unknown-key` finding for `owner`

### Requirement: Keep other packs when one is invalid
When validation uses a pack that does not parse, the system SHALL report a `rule-pack-invalid` error with the pack's
path and line, SHALL use no rule of that pack, and SHALL keep the rules of the other packs and profiles.

#### Scenario: One invalid pack of two
- **WHEN** a caller validates with one valid pack and one invalid pack
- **THEN** the report holds a `rule-pack-invalid` error for the invalid pack and the findings of the valid pack

### Requirement: Merge rule layers
The system SHALL merge rule layers in this order: the policy root, then bundle layers, then the command-line layer. A
more specific layer SHALL be able to add a rule and raise a severity. It SHALL be able to lower a severity or turn a
rule off only when the policy root marks the rule overridable. A refused change SHALL give a `rule-override-refused`
finding, and a rule that a layer turns off SHALL give a `rule-disabled` information finding.

#### Scenario: Lowered severity refused
- **WHEN** the policy root sets `decision-needs-owner` to `error` without marking it overridable, and a bundle layer
  sets it to `warn`
- **THEN** the merged severity is `error`, and the merge reports `rule-override-refused`

#### Scenario: Overridable rule turned off
- **WHEN** the policy root marks `duplicate-title` overridable, and the command-line layer turns it off
- **THEN** the merged plan does not run `duplicate-title`, and the merge reports `rule-disabled`

#### Scenario: Same rule name defined again
- **WHEN** the policy root and a bundle layer each define a rule named `decision-needs-owner`, and neither uses
  `replaces`
- **THEN** the policy root's rule is kept, and the merge reports `rule-override-refused` that names both definitions

### Requirement: Scope bundle-layer rules to their bundle
A rule that a bundle layer adds SHALL select only documents of that bundle before its check runs, so a check over
several documents (`unique`, `links`) sees only that bundle. The link graph SHALL stay whole, so a `links` check can
still count targets in other bundles. A pack's vocabulary SHALL apply to the documents its layer covers.

#### Scenario: Bundle-local uniqueness
- **WHEN** bundles `design` and `ops` each hold a decision titled `X`, and a pack with `unique: title` for decisions is
  installed only on the `design` layer
- **THEN** the rule reports no finding

#### Scenario: Same pack at the policy root
- **WHEN** the same pack is installed at the policy root instead
- **THEN** the rule reports one finding for each of the two decisions

#### Scenario: Bundle vocabulary
- **WHEN** a pack on the `design` layer defines the key `owner`, and both bundles have a concept with `owner: x`
- **THEN** the report holds a `frontmatter-unknown-key` finding for `owner` in `ops` only

### Requirement: Replace rules
When a pack rule has `replaces: RULE`, the system SHALL turn off the named rule in the layers below and run the new
rule in its place. When no lower layer defines that rule, the system SHALL report `rule-pack-invalid` and name both
rules.

#### Scenario: Replace an inherited rule
- **WHEN** a bundle pack defines `design-decision-needs-owner` with `replaces: decision-needs-owner`
- **THEN** only `design-decision-needs-owner` runs for that bundle

### Requirement: Explain merge results
A merge SHALL return the active rules with their effective severities, the layer that set each severity, the rule that
each one replaces, and the findings for refused or disabled changes. The same layers SHALL always give the same result.

#### Scenario: Deterministic merge
- **WHEN** a caller merges the same layers twice
- **THEN** both results list the same rules in the same order with the same findings

### Requirement: Test packs with their own cases
The system SHALL parse each test case into a fixture path, relative to the pack, and expected findings, each with a
rule name, a bundle path and an optional line. Comparing a fixture run with a test case SHALL give the missing and the
unexpected findings, and SHALL count only the findings of the pack's own rules. An expectation without a line SHALL
match any line. Each actual finding SHALL meet at most one expectation.

#### Scenario: Expectation without a line
- **WHEN** a test case expects `decision-needs-owner` at `/decisions/0001.md` with no line, and the run reports it on
  line 3
- **THEN** the comparison lists nothing as missing or unexpected

#### Scenario: Repeated finding
- **WHEN** a test case expects the same rule and path twice, and the run reports it once
- **THEN** the comparison lists one expectation as missing

#### Scenario: Missing finding
- **WHEN** a test case expects a finding that the fixture run does not give
- **THEN** the comparison lists it as missing

#### Scenario: Built-in finding is ignored
- **WHEN** the fixture run also gives a built-in `concept-missing-title` finding
- **THEN** the comparison does not list it as unexpected

### Requirement: Accept mission-control's documented pack format
The system SHALL accept every key of the pack format that moonrockz/mission-control v0.3.0 documents:
- pack keys: `pack`, `description`, `vocabulary` (with `key`, `description`, `values`), `rules`, `tests`
- rule keys: `name`, `description`, `severity`, `select`, the five checks, `overridable`, `replaces`

The system SHALL reject every other key.

#### Scenario: Full format example
- **WHEN** a caller parses the format example from mission-control's rule-pack documentation, which uses every key
- **THEN** parsing succeeds and every documented value is present in the pack

### Requirement: Behave like mission-control on its pack tests
The system SHALL pass a parity suite ported from mission-control v0.3.0's rule-pack tests (`packs_test`,
`checks_test`, `layers_test`, `invalid_test`). Each ported case SHALL keep the original's inputs and expected rule
names, subjects, lines and counts, and SHALL cite its source test.

#### Scenario: Parity suite
- **WHEN** the ported parity suite runs
- **THEN** every case gives the findings and merge results that its mission-control source expects
