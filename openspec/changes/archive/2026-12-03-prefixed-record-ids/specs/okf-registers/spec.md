# Spec Delta

## ADDED Requirements

### Requirement: Read an id that a person writes
A register SHALL read an id from a text in any letter case, with or without zeros in front of the number. A text with
anything else in it SHALL give no id.

#### Scenario: Short form
- **WHEN** a person writes `ui-2`, and the width of the register is 4
- **THEN** the id is `UI-0002`

#### Scenario: More than an id
- **WHEN** a person writes `UI-0002-local-web-host`
- **THEN** it gives no id

### Requirement: Keep the former ids of a record
A register SHALL be able to name a key with the ids that a record had before. The register SHALL give them in the order in
which they are written, and SHALL leave out a text that is not an id. A former id SHALL NOT count as a duplicate id, and
SHALL NOT be a target of `superseded_by` or `supersedes`.

#### Scenario: Record with a former id
- **WHEN** the register names the key `former_ids`, and `UI-0001-host.md` has `former_ids: ["0036"]`
- **THEN** the record has the id `UI-0001` and the former id `0036`

#### Scenario: Former id that another record has now
- **WHEN** the same bundle also has `0036-other.md`
- **THEN** no id is listed as a duplicate, and `superseded_by: 0036` names `0036-other.md` only

### Requirement: Find the records that a person means
A register SHALL find the records of a bundle for an id, or for a file name without `.md`. Records that have the id now
SHALL come before every record that had it. The result SHALL say whether it is by a former id. A host that has its own type for
a record SHALL be able to use the same search.

#### Scenario: Current id
- **WHEN** `0036-other.md` has the id `0036`, and `UI-0001-host.md` had it
- **THEN** `0036` finds only `0036-other.md`

#### Scenario: Former id
- **WHEN** no record has the id `0036`, and `UI-0001-host.md` had it
- **THEN** `0036` finds `UI-0001-host.md`, by its former id

### Requirement: Give the next free id
For a prefix, or for ids without one, a register SHALL give the id with the number after the highest one in the bundle.
Former ids SHALL count, so that an id is not given to a second record.

#### Scenario: First id of a prefix
- **WHEN** no record of the bundle has or had an id with the prefix `UI`
- **THEN** the next id for `UI` is `UI-0001`

#### Scenario: Highest id was given away
- **WHEN** the ids of the bundle are `0001` and `UI-0001`, and `UI-0001` had the id `0002`
- **THEN** the next id without a prefix is `0003`

#### Scenario: Very large number
- **WHEN** the highest id without a prefix is `99999999999`
- **THEN** the next one is `100000000000`
