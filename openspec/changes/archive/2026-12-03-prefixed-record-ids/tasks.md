# Tasks

Tracking: beads `morphir-nhx`. Design references (`ID-1`, `REK-2`, …) point to [design.html](design.html). There are two pull
requests, and each group is green on its own. Verify group 1 with `./mill morphir.knowledge.okf.{jvm,js,native}.test`, groups
2 and 3 with `./mill morphir.knowledge.hosting.{jvm,js,native}.test`, and the others with `mise run kb:test` and
`mise run kb:check`, unless a task says otherwise.

**Pull request 1: the libraries**

## 1. OKF library: find and number records (ID-1, ID-2)

- [x] 1.1 Add `Register.formerIdsKey` and `BundleRecords.formerIds`. Verify with a test for each scenario of "Keep the former
  ids of a record".
- [x] 1.2 Add `readId`, `idOfFile`, `find` and `nextId` to `Register`, over the parsers of `RecordId`, and `find` and `nextId` to
  `BundleRecords`, over those of `Register`. Verify with a test for each scenario of "Read an id that a person writes", "Find
  the records that a person means" and "Give the next free id".
- [x] 1.3 Update the README section about registers, with the example in `ReadmeTests`, and `CHANGELOG.md`. Verify with
  `./mill --ticker false -i ci.lint`.

## 2. Hosting library: the store (STO-1)

- [x] 2.1 Add `StoreEdits` with `applied`, and verify its scenario with a check of the edited snapshot.
- [x] 2.2 Find out on all three platforms if the atomic move of Kyo replaces a file, and if it can refuse an existing file or a
  symbolic link without a target. It replaces, and it cannot refuse, so STO-1 says that the store looks first. Verify both with
  the tests of the disk store.
- [x] 2.3 Add `KnowledgeStore`, its errors in `HostingException`, and the stores over memory and disk. Verify with a test for
  each scenario of "Supply a store that can write", "Write each file completely or not at all", "Refuse edits that are out of
  date" and "Write only inside the knowledge directory", on all three platforms. Extend the browser test with a plan and a commit
  in memory.
- [x] 2.4 Verify that `applied` and a commit on disk give the same next snapshot.

## 3. Hosting library: a new id for a record (ID-2, REK-2, REK-3)

- [x] 3.1 Add `former_ids` to the keys of `RecordProfile` and to both registers. Verify that it is not an unknown key.
- [x] 3.2 Add the list of all references with their targets, and its comparison for two snapshots. Verify with a test for each
  scenario of "Keep what every reference names", where the test edits the texts itself. Do this before the editor exists.
- [x] 3.3 Add `RecordEditor` with the plan for the file of the record and for every reference. Verify with a test for each
  scenario of "Plan a new id for a record" and "Change the references to the record", also with CRLF, a fragment in a link, a
  relative and a bundle-rooted link, two links on one line, a flow list and a block list in `supersedes`, and a `former_ids` that
  already has an entry.
- [x] 3.4 Add the refusals, the checks of the host and the list of mentions. Verify with a test for each scenario of "Refuse a
  new id that is not safe", "Check a plan before it is written" and "List the mentions that a plan does not change".
- [x] 3.5 Update the README with an example that a test runs, and `CHANGELOG.md`. Verify with
  `./mill --ticker false -i ci.lint` and with `publishArtifacts` on all three platforms.

**Pull request 2: the tool and the first prefixes**

## 4. Ids in every command (ID-1, ID-2, ID-3)

- [x] 4.1 Use the registers in `Intent`, `Decision`, `KbIntent.findAll`, `KbDecision.findAll` and `SuccessorRef`, and delete
  their code for digits. Verify with a test for each scenario of "Accept every form of a record id", with subprocess tests for
  `intent show`, `intent start`, `intent supersede --by` and `decision show`.
- [x] 4.2 Follow a former id in the commands that show, and refuse it in those that change. Verify with a test for each
  scenario of "Find a record by a former id".
- [x] 4.3 Add `kb intent new --prefix`. Verify with a test for each scenario of "Create an intent with a prefix", and that the
  generated intent index has the prefixed records in order.

## 5. The `kb record rekey` command (REK-1, REK-4)

- [x] 5.1 Make the plans of `kb check` and `kb intent check` available without a run, so that the command gives the same ones to
  the editor. Verify that the output of both commands on this repository does not change.
- [x] 5.2 Add the command with its preview, `--prefix`, `--id`, `--write` and `--json`. Verify with subprocess tests in a scratch
  git repository for each scenario of "Show a new id before it is written" and "Write a new id that is checked".
- [x] 5.3 Add the search in the tracked files outside `kb/bundles`. Verify with a scratch git repository for each scenario of
  "List the mentions in the rest of the repository", and with a directory that is not a git repository, where the command says
  that it did not search.

## 6. Documentation

- [x] 6.1 Update `references/commands.md`, `references/decisions.md`, `references/checks.md`, the `kb` and `intent` skills and
  `kb/AGENTS.md`: how to register a prefix, when to use one, and how to give a record a new id. Remove the text that says not
  to register a prefix yet. Verify with `mise run kb:check`.
- [x] 6.2 Update the capability `knowledge-base-tooling.md`, the log of its bundle and `CHANGELOG.md`. Verify with
  `mise run kb:check`.

## 7. The first prefixes (DAT-1)

- [x] 7.1 Register `ENG`, `EXT`, `KB`, `RULE` and `UI` in the root index of the intent bundle, with the texts of DAT-1, in a
  commit of its own. Verify with `mise run kb:check`.
- [x] 7.2 Compare the two files “Local web host and GitHub connection settings” again, and delete the `0035` one when only the
  number, the state and the day are different. Run `kb refresh`. Verify that `kb check` has no new finding.
- [x] 7.3 Run `kb record rekey 0036-local-web-host-and-github-connection-settings --prefix UI --write` and `kb refresh`, in a
  commit of its own. Read the listed lines outside `kb/bundles`, and correct those that are links. Put the output of the command
  in the pull request. Verify that `kb intent check` reports no `intent-duplicate-id`, and no finding that it did not report
  before.
- [x] 7.4 Run `mise run kb:sync`, `mise run openspec:verify` and the lint, and verify that all pass. The jobs of the pull
  request run the rest.

## Workflow follow-up

- Follow AGENTS.md for review, pull request, archive and tracker closure.
