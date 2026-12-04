# knowledge-base-records Specification

## Purpose

Defines how the `kb` commands find, create and rekey the records of this repository's registers, which are the decision
records and the intents. A record id is a number, or a registered prefix for an area and a number.

Running example: the intent bundle registers `UI` in `record_prefixes`, and has `0001-a.md`, `0036-other.md` and
`0036-local-host.md`. A design note links to `0036-local-host.md`.

## Requirements

### Requirement: Accept every form of a record id
Every command that takes a record SHALL accept its id in any letter case and without zeros in front, and its file name
without `.md`. When the text names several records, the command SHALL fail and list their file names. This SHALL include the
successor in `intent supersede --by`. `kb record rekey` SHALL also accept `bundle-label:/path.md`.

#### Scenario: Id with a prefix
- **WHEN** the bundle has `UI-0001-local-host.md`, and an author runs `kb intent show ui-1`
- **THEN** the command shows that intent with the id `UI-0001`

#### Scenario: Shared number
- **WHEN** an author runs `kb intent show 0036` in the running example
- **THEN** the command exits with a non-zero code, and lists `0036-local-host` and `0036-other`

#### Scenario: Same file name in two bundles
- **WHEN** two bundles have the decision `0001-use-yaml.md`, and an author runs `kb record rekey 0001-use-yaml --prefix KB`
- **THEN** the command fails and lists both as `bundle-label:/path.md`, and each of those texts names one record

### Requirement: Find a record by a former id
When no record in the bundles of the search has an id now, a command SHALL find the record that had it, and SHALL say on
the standard error stream that the id changed. A command that changes a record SHALL fail instead, and name the new id.

#### Scenario: Show by a former id
- **WHEN** `UI-0001-local-host.md` has `former_ids: ["0036"]`, no record has the id `0036`, and an author runs
  `kb intent show 0036 --json`
- **THEN** the standard output has the JSON of `UI-0001`, and the standard error stream says that `0036` is now `UI-0001`

#### Scenario: Change by a former id
- **WHEN** an author runs `kb intent start 0036`, or `kb intent supersede 0001 --by 0036`, in the same knowledge base
- **THEN** no file changes, and the error names `UI-0001`

### Requirement: Create an intent with a prefix
`kb intent new --prefix` SHALL give the new intent the next free id of that prefix. Without the option, it SHALL give the
next free id without a prefix. It SHALL fail when the bundle does not register the prefix, and list the registered ones.

#### Scenario: First intent of an area
- **WHEN** an author runs `kb intent new --prefix UI` with a title in the running example
- **THEN** the file name starts with `UI-0001-`, and the heading has `UI-0001`

#### Scenario: Without a prefix
- **WHEN** an author runs `kb intent new` without `--prefix` in the running example
- **THEN** the file name starts with `0037-`

### Requirement: Show a new id before it is written
`kb record rekey` SHALL show the old and the new file, each line that would change, and the mentions that stay, and SHALL
write nothing without `--write`. With `--prefix`, the new id SHALL be the next free one, and with `--id`, the given one.
Exactly one of the two SHALL be given.

#### Scenario: Preview
- **WHEN** an author runs `kb record rekey 0036-local-host --prefix UI`
- **THEN** the output has the new file `UI-0001-local-host.md` and the changed line of the design note, no file changes, and
  the command exits with 0

#### Scenario: Both options
- **WHEN** an author gives `--prefix UI` and `--id UI-0007`
- **THEN** the command fails and says that only one of the two is possible

### Requirement: Write a new id that is checked
With `--write`, `kb record rekey` SHALL write the files only when every reference keeps its target, and neither `kb check` nor
`kb intent check` would report more. Afterwards, it SHALL read the files again and compare both again. It SHALL refuse to write
when `kb/bundles` has changes that are not in a commit, or is not in a git repository. When it fails after the first file was
written, the error SHALL give the command that restores the files.

#### Scenario: Verified change
- **WHEN** an author runs `kb record rekey 0036-local-host --prefix UI --write`
- **THEN** the files are as in the preview, the link of the design note is not broken, and neither check has a new finding

#### Scenario: Refused change
- **WHEN** a mirrored document links to the record
- **THEN** no file changes, the command exits with a non-zero code, and the error has the file and the line

#### Scenario: Uncommitted text
- **WHEN** a document in `kb/bundles` has a paragraph that is not in a commit, and an author runs the command with `--write`
- **THEN** no file changes, and the error names the document

#### Scenario: Decisions only
- **WHEN** no bundle has intents, and an author gives a decision a new id
- **THEN** the checks of `kb check` decide alone

### Requirement: List the mentions in the rest of the repository
`kb record rekey` SHALL list the lines of the tracked text files outside `kb/bundles` that have the old file name, or the old
id after the word `intent` or `decision` in any letter case. It SHALL NOT change them, and SHALL list the two kinds apart.

#### Scenario: Link in a README
- **WHEN** `morphir/appkit/README.md` links to the old file, and the record gets a new id
- **THEN** the output has that file and line below the old file name

#### Scenario: Comment in code
- **WHEN** a source file has the comment `// See intent 0036.`
- **THEN** the output has that file and line as a mention

### Requirement: Register the first prefixes
The intent bundle SHALL register these prefixes:

- `ENG` for engines that run Morphir programs or logic programs
- `EXT` for extensions of Morphir, their protocol and their packages
- `KB` for the knowledge base, its checks and its tool
- `RULE` for rules and rule packs, and the languages to write them
- `UI` for screens, components and their hosts

No two intents of this repository SHALL share an id.

#### Scenario: New intent in a registered area
- **WHEN** an author runs `kb intent new --prefix EXT` with a title on this repository, and no intent has or had an id with
  that prefix
- **THEN** the new intent has the id `EXT-0001`

#### Scenario: Shared ids
- **WHEN** `kb intent check` runs on this repository
- **THEN** it reports no `intent-duplicate-id` finding
