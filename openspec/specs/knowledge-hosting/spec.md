# knowledge-hosting Specification

## Purpose

Defines the library that lets any host work with an OKF knowledge base. A host is a command-line tool, a desktop, a server
or an agent process. The host supplies the access to the files, and the library supplies the operations. This is the first
part of it: the checks.

Running example: the store has `kb/bundles/acme/index.md` with `okf_version: "0.3"`, `kb/bundles/acme/orders.md`, which
links to `../../../docs/guide.md`, and `docs/guide.md`.

## Requirements

### Requirement: Read only through the host's reader
A check SHALL get every file, and every answer about whether a path exists, from the reader that the host supplies. A check
SHALL need no capability that can write. All answers of one check SHALL come from one snapshot of the reader.

#### Scenario: Knowledge base in memory
- **WHEN** a host supplies a reader over a map with the running example, and runs a check
- **THEN** the report is the same as for the same files on disk

#### Scenario: Unsaved text
- **WHEN** the reader of an editor gives a text of `orders.md` that is not on disk
- **THEN** the findings are about that text

#### Scenario: Unsaved rename
- **WHEN** the snapshot of an editor has `sales.md` in place of `orders.md`, and the disk still has `orders.md`
- **THEN** a link to `orders.md` is broken, and a link to `sales.md` is not

### Requirement: Supply readers for memory and disk
The library SHALL supply a reader over a map of store paths to texts and a set of other paths, and a reader over a
directory on disk. Neither reader SHALL give a file below a path segment that starts with `.`.

#### Scenario: Directory on disk
- **WHEN** the disk reader has the root of the running example and the knowledge directory `kb/bundles`
- **THEN** its snapshot has the texts of `index.md` and `orders.md`, and not the text of `docs/guide.md`

#### Scenario: Directory that does not exist
- **WHEN** the knowledge directory does not exist
- **THEN** the snapshot fails with a typed error that names the directory

### Requirement: Stay inside the store on disk
The disk reader SHALL read only regular files, and SHALL NOT go through a symbolic link below the knowledge directory. It
SHALL say that a path exists only when the real path is inside the store. It SHALL fail when the knowledge directory is
outside the store after its links are resolved.

#### Scenario: Linked file
- **WHEN** `kb/bundles/acme/secret.md` is a symbolic link to a file outside the store
- **THEN** the snapshot does not have it, and a link to it is broken

#### Scenario: Linked directory
- **WHEN** `kb/bundles/other` is a symbolic link to a directory with a bundle
- **THEN** the snapshot has no file of that bundle

#### Scenario: Store behind a link
- **WHEN** the root of the store is itself a symbolic link to a directory
- **THEN** the check reads the files as usual

### Requirement: Find the bundles of a snapshot
A bundle root SHALL be a directory whose `index.md` has the key `okf_version`, and the library SHALL NOT search for another
root below it. The label of a bundle SHALL be its path below the knowledge directory. A Markdown file in no bundle SHALL be
a stray, except a `README.md`. When the frontmatter of an `index.md` cannot be read, a line that starts with `okf_version:`
SHALL be enough.

#### Scenario: Root index with a YAML error
- **WHEN** the root index of `acme` has `okf_version: "0.3"` and a line that is not YAML
- **THEN** `acme` is a bundle, and the report has a `frontmatter-invalid` error for its index

#### Scenario: Grouped bundle
- **WHEN** the snapshot has the bundle root `kb/bundles/morphir/guide`
- **THEN** its label is `morphir/guide`

#### Scenario: File next to the bundles
- **WHEN** the snapshot has `kb/bundles/notes.md` and `kb/bundles/README.md`, and neither is in a bundle
- **THEN** `notes.md` is a stray, and `README.md` is not

### Requirement: Ask the reader about links that leave the bundles
A check SHALL ask the reader which targets of unresolved links exist in the store, and SHALL accept a link to one that
exists. It SHALL NOT ask about any other path.

#### Scenario: Link to a repository file
- **WHEN** the running example is checked
- **THEN** the reader is asked about `docs/guide.md` only, and no link finding is reported

### Requirement: Check with the plan of the host
A check SHALL run the rules, profiles and severities of the plan that the host gives, and SHALL return the report of the
OKF library. The plan SHALL be able to set the instant for rules about time. Without one, the check SHALL use the current
time of the Kyo clock.

#### Scenario: Fixed instant
- **WHEN** a concept has `stale_after: 2026-11-01`, and the plan has the instant `2026-12-02T00:00:00Z`
- **THEN** the report has a `stale-after-passed` finding

#### Scenario: Profile that changes what is read
- **WHEN** a profile of the plan treats `templates/decision.md` as an asset, and another one adds a link to `docs/guide.md`
- **THEN** the template is not checked as a document, and the reader is asked about `docs/guide.md`

#### Scenario: Host without register rules
- **WHEN** the plan has no register profile, and a decision record has an unknown state
- **THEN** the report has no `decision-*` finding

### Requirement: Give the documents with the report
The result of a check SHALL have the report and the set of documents that it is about. That set SHALL give the path in the
store of each document that a finding names.

#### Scenario: File of a finding
- **WHEN** the report has a finding about `orders.md` of the bundle `acme`
- **THEN** the host gets the path `kb/bundles/acme/orders.md` for it

### Requirement: Hold mirrored trees to the rules of the host
A plan SHALL be able to name mirrored trees and the rules that apply to their documents. In such a tree, `index.md` and
`log.md` SHALL be ordinary concepts, and a finding of any other rule about a document there SHALL be dropped.

#### Scenario: Rule that is not named
- **WHEN** the plan names the mirrored tree `kb/bundles/up/sources` and only the rule `frontmatter-invalid`, and a document
  there has `status: partial`
- **THEN** the report has no finding about that document

### Requirement: Compare pinned sources with the host's history
For a source that is pinned to a commit of a GitHub repository, a check SHALL ask the history that the host supplies. It
SHALL report `source-ref-missing` (information) without a checkout, `source-commit-drift` (warning) when the checkout is at
another commit, and `source-path-missing` (warning) when the path is not in the checkout. These severities SHALL be fixed. A
history that knows nothing SHALL give no finding.

#### Scenario: Checkout at another commit
- **WHEN** a source is pinned to a commit, and the checkout of that repository is at a different commit
- **THEN** the report has a `source-commit-drift` warning

#### Scenario: Short commit
- **WHEN** a source is pinned to the first seven characters of the commit of the checkout
- **THEN** the report has no `source-commit-drift` finding

#### Scenario: Two problems
- **WHEN** the checkout is at another commit, and the path is not there
- **THEN** the report has a `source-commit-drift` and a `source-path-missing` warning

#### Scenario: Directory without a repository
- **WHEN** the directory of the checkout is not a git checkout, and has the path
- **THEN** the report has no finding about the source

#### Scenario: Host without git
- **WHEN** the host supplies the history that knows nothing
- **THEN** the report has no `source-ref-missing`, `source-commit-drift` or `source-path-missing` finding

### Requirement: Stay inside the checkouts
The history over checkouts SHALL look only for directories with a normal owner name and repository name below its
directory, and only for paths inside the checkout after links are resolved.

#### Scenario: Owner that climbs
- **WHEN** a source has the resource `https://github.com/../x/blob/0123456/README.md`
- **THEN** it is not a pinned source, and nothing is read for it

#### Scenario: Path that climbs
- **WHEN** a source has the path `../../other/README.md`, which exists outside the checkout
- **THEN** the report has a `source-path-missing` warning

### Requirement: Fail with typed errors
When the reader or the history cannot do its work, a check SHALL fail with a typed error that names the path or the
repository, and SHALL NOT return a report for a part of the knowledge base.

#### Scenario: Unreadable file
- **WHEN** the reader cannot read `kb/bundles/acme/orders.md`
- **THEN** the check fails with an error that names that path

### Requirement: Offer the register rules as a profile
The library SHALL supply one profile for the records of this repository's two registers, decisions and intents. A host SHALL
be able to turn on the rules of either register, of both or of neither. The profile SHALL define the keys of both registers
in every case. The specification `knowledge-base-conformance` defines the rules.

#### Scenario: Only decisions
- **WHEN** the profile has the rules for decisions only, and the store has an unknown state in a decision and in an intent
- **THEN** the report has `decision-state-unknown`, no `intent-*` finding, and no `frontmatter-unknown-key` for the intent

#### Scenario: Both registers
- **WHEN** the profile has the rules for both, and a decision and an intent each name their successor by its id
- **THEN** the report has one `superseded-by-id` warning for each of them, and no `rule-override-refused` finding

### Requirement: Run on every platform of the OKF library
The library SHALL be published for the JVM, Scala.js and Scala Native. The operations and the reader over memory SHALL NOT
need a filesystem or a process.

#### Scenario: Browser host
- **WHEN** a Scala.js application without Node modules uses the checks with the reader over memory
- **THEN** it links, and the check runs and gives the report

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
