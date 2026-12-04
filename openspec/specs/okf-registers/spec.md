# okf-registers Specification

## Purpose

Defines how the OKF library reads the concepts of one type as the records of a register, such as decision records. It
covers which concepts are records, record ids and their prefixes, states, duplicate ids and supersession between records.
It is based on the read side of the registers of moonrockz/mission-control.

Running example: bundle `acme` has the register of type `Decision Record`, with the states `Proposed`, `Accepted` and
`Superseded`, the superseded state `Superseded`, and the key `supersedes`. It holds `decisions/0001-use-csv.md`
(`state: Superseded`, `status: deprecated`, `superseded_by: /decisions/0002-use-yaml.md`) and
`decisions/0002-use-yaml.md` (`state: Accepted`, `supersedes: ["0001"]`).

## Requirements

### Requirement: Read the concepts of one type as records
A register SHALL give a record for each concept whose `type` is the type of the register, without letter case, in each
bundle where the register applies. A register SHALL apply to every bundle, or, when it names a bundle flag, only to the
bundles whose root `index.md` has that key with the value `true`, as a boolean or as text, without letter case. A caller
SHALL be able to leave out concepts.

#### Scenario: Type without letter case
- **WHEN** a concept of `acme` has `type: decision record`
- **THEN** it is a record of the register

#### Scenario: Bundle without the flag
- **WHEN** a register names the bundle flag `intent`, and the root index of `acme` has no `intent` key
- **THEN** the register gives no record for `acme`

#### Scenario: Concept that the caller leaves out
- **WHEN** the caller leaves out `decisions/0002-use-yaml.md`
- **THEN** it is not a record, and the successor of record `0001` is unresolved

### Requirement: Take record ids from file names
The id of a record SHALL be a number, or a prefix, a hyphen and a number, at the start of its file name. A prefix SHALL be
an upper-case ASCII letter and then one or more upper-case ASCII letters or digits. The number SHALL have zeros in front
up to the width of the register, which is 4 by default. The rest of the file name SHALL NOT be a part of the id. A record
whose file name starts with neither form SHALL have no id.

#### Scenario: Short number
- **WHEN** a record is in `decisions/7-use-kyo.md`
- **THEN** its id is `0007`

#### Scenario: Number with a prefix
- **WHEN** a record is in `decisions/UI-2-local-web-host.md`
- **THEN** its id is `UI-0002`, with the prefix `UI`

#### Scenario: Prefix in lower case
- **WHEN** a record is in `decisions/ui-0002-local-web-host.md`
- **THEN** it has no id

#### Scenario: No number
- **WHEN** a record is in `decisions/use-kyo.md`
- **THEN** it has no id, and it is still a record

### Requirement: Read the registered prefixes of a bundle
A register SHALL be able to name a key of the root `index.md` that registers prefixes. The value SHALL be a mapping from
each prefix to the text that says what it is for. The register SHALL give the registered prefixes of a bundle, and the
entries that are not a prefix with a text. A value that is not a mapping SHALL be one such entry.

#### Scenario: Entry that is not a prefix
- **WHEN** the root index has `record_prefixes: {ui: Screens, KB: }`
- **THEN** the entries `ui` and `KB` are listed as malformed, and no prefix is registered

#### Scenario: List
- **WHEN** the root index has `record_prefixes: [UI]`
- **THEN** one entry is listed as malformed, and no prefix is registered

### Requirement: Find records with an unregistered prefix
A register that names a key for prefixes SHALL list the records of a bundle whose prefix is not registered in that bundle.
A record without a prefix SHALL NOT need a registration. A register that names no such key SHALL accept every prefix.

#### Scenario: Registered prefix
- **WHEN** the register names the key `record_prefixes`, the root index of `acme` has `record_prefixes: {UI: Screens}`,
  and `acme` has the records `UI-0001` and `0001`
- **THEN** the prefix `UI` is registered with the text `Screens`, and no record is listed as unregistered

#### Scenario: Prefix of another bundle
- **WHEN** only another bundle registers `UI`, and `acme` has the record `UI-0001`
- **THEN** `UI-0001` is listed as unregistered

#### Scenario: Register without a key for prefixes
- **WHEN** the register names no key for prefixes, and `acme` has the record `UI-0001`
- **THEN** no record is listed as unregistered

### Requirement: Read states as written
A record SHALL have the text of its state key as its state, and no state when the key is absent. The register SHALL say
which of its states the text is, without letter case, hyphens and spaces. A register SHALL NOT be created when one of its
superseded states is not one of its states, or when the width of its ids is not from 1 to 9.

#### Scenario: Unknown state
- **WHEN** a record has `state: Done`
- **THEN** its state is `Done`, and the register does not know it

#### Scenario: State with a hyphen
- **WHEN** a register has the state `InProgress`, and a record has `state: in-progress`
- **THEN** the register knows it as `InProgress`

#### Scenario: Superseded state that is no state
- **WHEN** a caller creates a register with the states `Open` and `Closed` and the superseded state `Replaced`
- **THEN** the creation fails with an error that names `Replaced`

### Requirement: Find records that share an id
A register SHALL list each id that more than one record of one bundle has, with those records. It SHALL NOT compare
records of different bundles.

#### Scenario: Two records with one id
- **WHEN** `acme` also has `decisions/0002-use-json.md`
- **THEN** the id `0002` is listed with both records

#### Scenario: Same number with another prefix
- **WHEN** `acme` also has `decisions/UI-0002-local-web-host.md`
- **THEN** no id is listed

#### Scenario: Same id in two bundles
- **WHEN** another bundle has a record with the id `0001`
- **THEN** no id is listed

### Requirement: Resolve a successor by path or by id
The `superseded_by` of a record SHALL name a successor in the same register and bundle. A text that is a complete record
id, with or without a prefix, SHALL be an id. Any other text SHALL be a path that resolves as an OKF path field. The result
SHALL have the text, its form, and whether it names no record, one record, or several.

#### Scenario: Path
- **WHEN** the successor of record `0001` is resolved
- **THEN** it is record `0002`, named by a path

#### Scenario: Unquoted id with a leading zero
- **WHEN** record `0001` has the unquoted value `superseded_by: 0002`
- **THEN** the successor is record `0002`, named by its id

#### Scenario: Path to a concept that is no record
- **WHEN** record `0001` has `superseded_by: /notes.md`, which is a concept of another type
- **THEN** the successor names no record

#### Scenario: Id of two records
- **WHEN** `acme` also has `decisions/0002-use-json.md`, and record `0001` has `superseded_by: 0002`
- **THEN** the successor names two records, and with `superseded_by: /decisions/0002-use-yaml.md` it names one

### Requirement: Resolve a predecessor by id or by name
An entry of the `supersedes` key SHALL name a record of the same register and bundle by its id, or by its file name without
`.md`. When the entry has text after the id, the complete file name SHALL match.

#### Scenario: Id with a prefix
- **WHEN** record `UI-0003` has `supersedes: [UI-0002]`
- **THEN** it names the record `UI-0002`, and not the record `0002`

#### Scenario: File name
- **WHEN** record `0002` has `supersedes: [0001-use-csv]`
- **THEN** it names the record `0001`

#### Scenario: Correct number with other words
- **WHEN** record `0002` has `supersedes: [0001-use-json]`
- **THEN** the entry names no record

### Requirement: Report supersession problems
For the records of one bundle, a register SHALL report a record in a superseded state without `superseded_by`, a
`superseded_by` or a `supersedes` entry that names no record, and a pair where only one record names the other. It SHALL
check pairs only when it has a `supersedes` key. A problem SHALL be about the record that holds the reference, or about
the superseded record when it holds none.

#### Scenario: Both records agree
- **WHEN** the running example is checked
- **THEN** there is no problem

#### Scenario: Only the new record names the old one
- **WHEN** record `0001` has no `superseded_by` and `state: Accepted`
- **THEN** one problem says that `0002` names `0001`, and `0001` does not name `0002`

#### Scenario: Unknown predecessor
- **WHEN** record `0002` has `supersedes: ["0001", "0009"]`
- **THEN** one problem says that `0009` names no record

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
