# Spec Delta

## ADDED Requirements

### Requirement: Supply a store that can write
The library SHALL supply a store over memory and one over a directory on disk. A store SHALL be a reader that also commits
edits: new texts for files of the knowledge directory, and files to delete. A check SHALL still need only a reader.

#### Scenario: Edits on disk
- **WHEN** a host commits a new text for `a.md`, and the deletion of `b.md`
- **THEN** the disk has the new text, and it does not have `b.md`

#### Scenario: Directory of a new file
- **WHEN** a host commits a file in a directory that does not exist
- **THEN** the store makes the directory and writes the file

### Requirement: Refuse edits that are out of date
A commit SHALL compare each file that it changes with the snapshot from which the edits were made. When one is different,
new or gone, it SHALL fail with a typed error that names the file, and SHALL write nothing.

#### Scenario: File changed after the plan
- **WHEN** another process changes `a.md` after the plan was made, and the host commits an edit of `a.md` and one of `b.md`
- **THEN** the commit fails with an error that names `a.md`, and `b.md` is not changed

#### Scenario: New file that exists
- **WHEN** the edits create `UI-0001-host.md`, and that file exists now
- **THEN** the commit fails with an error that names it

### Requirement: Write only inside the knowledge directory
A store SHALL refuse an edit of a file outside the knowledge directory, below a path segment that starts with `.`, or
behind a symbolic link.

#### Scenario: File behind a link
- **WHEN** `kb/bundles/other` is a symbolic link to a directory, and the edits write `kb/bundles/other/a.md`
- **THEN** the commit fails with a typed error, and nothing is written

### Requirement: Plan a new id for a record
The library SHALL plan the edits that give one record a new id: the file name, where the words after the id stay, the first
heading when it starts with the old id, and the old id in `former_ids`. The plan SHALL write nothing.

#### Scenario: Intent with its id in the heading
- **WHEN** `0036-local-host.md` has the heading `# 0036: Local host`, and it gets the id `UI-0001`
- **THEN** the plan has the file `UI-0001-local-host.md` with the heading `# UI-0001: Local host` and
  `former_ids: ["0036"]`, and the old file is deleted

#### Scenario: Rest of the file
- **WHEN** the plan is made for any record
- **THEN** every other line of its file is the same, with the same line endings

### Requirement: Change the references to the record
The plan SHALL change each reference to the record in the authored documents of the knowledge directory: the destinations of
links, `superseded_by`, the entries of `supersedes`, `capability`, and the `resource` of a source. In the text of a link to
the record, it SHALL also change the old id. It SHALL NOT change a mirrored document.

#### Scenario: Link from another bundle
- **WHEN** a design note has the link `[intent 0036](../../intent/0036-local-host.md#approach)`
- **THEN** the plan changes it to `[intent UI-0001](../../intent/UI-0001-local-host.md#approach)`

#### Scenario: Same number in another link
- **WHEN** the same document has the link `[0036](/0036-other.md)`
- **THEN** that link does not change

#### Scenario: Reference by id
- **WHEN** a decision has `supersedes: ["0002", "0004"]`, and the decision `0004` gets the id `KB-0001`
- **THEN** the plan changes the key to `supersedes: ["0002", "KB-0001"]`

### Requirement: Refuse a new id that is not safe
The library SHALL refuse to plan a new id with an error that says why when the prefix is not registered in the bundle, when
a record has or had the new id, when the record is mirrored or has no id, or when a document names the record by an id that
two records share.

#### Scenario: Prefix that is not registered
- **WHEN** the bundle registers only `KB`, and a record gets the prefix `UI`
- **THEN** there is no plan, and the error names `UI`, the index and the registered prefixes with their texts

#### Scenario: Ambiguous reference
- **WHEN** `0036` is the id of two records, another record has `superseded_by: 0036`, and one of the two gets a new id
- **THEN** there is no plan, and the error names the record with the reference and asks for a path

### Requirement: Check a plan before it is written
The library SHALL check the knowledge base in memory as it is, and as the plan would make it, with the plan of checks that
the host gives. It SHALL refuse the plan when a finding is there only afterwards, and SHALL report that finding. A finding
about the record SHALL count as the same one under its old and its new file name.

#### Scenario: Reference that the plan cannot change
- **WHEN** a mirrored document or a link of an unusual form still points to the old file after the edits
- **THEN** the plan is refused, and the report has the `link-broken` finding with the file and the line

#### Scenario: Knowledge base with old findings
- **WHEN** the knowledge base has 24 warnings, and the planned one has 22 of them and no other
- **THEN** the plan is accepted

### Requirement: List the mentions that a plan does not change
A plan SHALL list each line of an authored document that has the old id as a word outside the references that it changes,
with the file and the line.

#### Scenario: Mention in a sentence
- **WHEN** a document has the sentence “See intent 0036 for the host.”
- **THEN** the plan lists that line and does not change it
