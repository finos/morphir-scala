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
