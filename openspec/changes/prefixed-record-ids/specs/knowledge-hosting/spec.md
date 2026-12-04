# Spec Delta

## ADDED Requirements

### Requirement: Supply a store that can write
The library SHALL supply a store over memory and one over a directory on disk. A store SHALL be a reader that also commits
edits: new texts for Markdown files of the knowledge directory, and Markdown files to delete. A check SHALL still need only a
reader.

#### Scenario: Edits on disk
- **WHEN** a host commits a new text for `a.md`, and the deletion of `b.md`
- **THEN** the disk has the new text, and it does not have `b.md`

#### Scenario: Edits seen before they are written
- **WHEN** a host asks the edits for their snapshot
- **THEN** it has the new text of `a.md` and not `b.md`, a check of it reports a link to `b.md` as broken, and a link to a file
  of the repository outside the knowledge directory still has its target

### Requirement: Write each file completely or not at all
A commit on disk SHALL replace each file in one step, and SHALL delete files last. When a step fails, the error SHALL name
the files that are already changed.

#### Scenario: Failure in the middle
- **WHEN** a commit changes `a.md` and `b.md` and deletes `c.md`, and the write of `b.md` fails
- **THEN** `b.md` has its old text, `c.md` exists, no temporary file stays, and the error names `a.md` as changed

### Requirement: Refuse edits that are out of date
A commit SHALL compare all texts and file names of the knowledge directory with the snapshot from which the edits were made.
When a file is different, new or gone, it SHALL fail with a typed error that names the file, and SHALL write nothing.

#### Scenario: File changed after the plan
- **WHEN** another process changes `a.md` after the plan was made, and the host commits an edit of `a.md` and one of `b.md`
- **THEN** the commit fails with an error that names `a.md`, and `b.md` is not changed

#### Scenario: File that the edits do not change
- **WHEN** the edits delete `0036-host.md`, and after the plan another process adds `note.md` with a link to it
- **THEN** the commit fails with an error that names `note.md`, and nothing is written

#### Scenario: New file that exists
- **WHEN** the edits create `UI-0001-host.md`, and something else that is not in the snapshot is at that path, such as a
  symbolic link without a target
- **THEN** the commit fails with an error that names it, and that link is still there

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
links, `superseded_by`, the entries of `supersedes`, `capability`, `resource`, and the `resource` of a source. In the text of
a link to the record, it SHALL also change the old id. It SHALL NOT change a mirrored document, or any character outside such a
reference.

#### Scenario: Link from another bundle
- **WHEN** a design note has the link `[intent 0036](../../intent/0036-local-host.md#approach)`
- **THEN** the plan changes it to `[intent UI-0001](../../intent/UI-0001-local-host.md#approach)`

#### Scenario: Same number in another link
- **WHEN** the same document has the link `[0036](/0036-other.md)`
- **THEN** that link does not change

#### Scenario: Old file name in another place of the line
- **WHEN** a line has a link to `/0036-local-host.md`, a link to `/archive/x0036-local-host.md`, the code
  `0036-local-host.md`, and a URL with a commit and that file name
- **THEN** only the first link changes

#### Scenario: Successor by a legacy id
- **WHEN** an intent has `superseded_by: 0040`, only one record has that id, and it gets the id `KB-0002`
- **THEN** the plan changes the value to the path of the new file, such as `/KB-0002-logic.md`

#### Scenario: Predecessor by id
- **WHEN** a decision has `supersedes: ["0002", "0004"]`, and the decision `0004` gets the id `KB-0001`
- **THEN** the plan changes the key to `supersedes: ["0002", "KB-0001"]`

### Requirement: Refuse a new id that is not safe
The library SHALL refuse to plan a new id with an error that says why when the prefix is not registered in the bundle, when
a record has or had the new id, when the record is mirrored or has no id, when a document names the record by an id or a file
name that two records share, when a link to the record has a fragment that starts with the old id, or when a file exists whose
name differs from the new one only in letter case.

#### Scenario: Prefix that is not registered
- **WHEN** the bundle registers only `KB`, and a record gets the prefix `UI`
- **THEN** there is no plan, and the error names `UI`, the index and the registered prefixes with their texts

#### Scenario: Ambiguous reference
- **WHEN** `0036` is the id of two records, another record has `superseded_by: 0036`, and one of the two gets a new id
- **THEN** there is no plan, and the error names the record with the reference and asks for a path

#### Scenario: Link to the heading with the id
- **WHEN** a document links to `/0036-local-host.md#0036-local-host`
- **THEN** there is no plan, and the error names that document and line

#### Scenario: Same name in another letter case
- **WHEN** the directory has `ui-0001-local-host.md`, and `0036-local-host.md` gets the id `UI-0001`
- **THEN** there is no plan, and the error names the existing file

### Requirement: Keep what every reference names
Before it gives a plan, the library SHALL compare all references of the knowledge base with those after the edits: the links
of all documents, also of mirrored ones, `resource`, the `resource` of a source, `superseded_by`, the entries of `supersedes`,
and `capability` in every state of an intent. Each one SHALL name the same document as before, where the old and the new file
of the record are the same document. Otherwise it SHALL refuse, with the document, the line, and the two targets.

#### Scenario: Link that the plan does not change
- **WHEN** a mirrored document, a link definition, or a destination with `%` escapes names the old file
- **THEN** there is no plan, and the error names the document and the line

#### Scenario: Path field without a finding
- **WHEN** a `resource` in a form that the plan does not change names the old file, and no rule would report it
- **THEN** there is no plan, and the error names the document and the key

#### Scenario: New file that takes over a reference
- **WHEN** in an OKF v0.2 bundle, `notes/a.md` has `resource: UI-0001-host.md`, which names the file of the bundle root, and a
  new id would make `notes/UI-0001-host.md`
- **THEN** there is no plan, and the error has both targets

### Requirement: Check a plan before it is written
The library SHALL run the checks that the host gives on the knowledge base as it is and as the plan would make it, at the
same instant. It SHALL refuse the plan when a rule has more findings of a severity about one file than before, and SHALL give
those findings. The old and the new file of the record SHALL count as the same file.

#### Scenario: One more finding of the same kind
- **WHEN** a file has one finding of a rule, and it would have two after the edits
- **THEN** the plan is refused

#### Scenario: Message with the file name
- **WHEN** a finding about an index has the old file name in its message before, and the new one after
- **THEN** it counts as the same finding

#### Scenario: Knowledge base with old findings
- **WHEN** the knowledge base has 24 warnings, and the planned one has 22 of them and no other
- **THEN** the plan is accepted

### Requirement: List the mentions that a plan does not change
A plan SHALL list each line of an authored document that, after the edits, still has the old file name, and each line that has
the old id as a word, with the file and the line. The line with `former_ids` SHALL NOT be in the list.

#### Scenario: Mention in a sentence
- **WHEN** a document has the sentence “See intent 0036 for the host.”
- **THEN** the plan lists that line and does not change it
