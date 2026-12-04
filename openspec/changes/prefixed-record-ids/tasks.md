# Tasks

Tracking: beads `morphir-nhx`. Design references (`ID-1`, `REK-2`, …) point to [design.html](design.html). There are two pull
requests, and each group is green on its own. Verify group 1 with `./mill morphir.knowledge.okf.{jvm,js,native}.test`, groups
2 and 3 with `./mill morphir.knowledge.hosting.{jvm,js,native}.test`, and the others with `mise run kb:test` and
`mise run kb:check`, unless a task says otherwise.

**Pull request 1: the libraries**

## 1. OKF library: find and number records (ID-1, ID-2)

- [ ] 1.1 Add `Register.formerIdsKey` and `RegisterRecord.formerIds`. Verify with a test for each scenario of "Keep the former
  ids of a record".
- [ ] 1.2 Add `Register.readId`, `Register.idOfFile`, `BundleRecords.find` and `BundleRecords.nextId`. Verify with a test for
  each scenario of "Read an id that a person writes", "Find the records that a person means" and "Give the next free id".
- [ ] 1.3 Update the README section about registers, with the example in `ReadmeTests`, and `CHANGELOG.md`. Verify with
  `./mill --ticker false -i ci.lint`.

## 2. Hosting library: the store (STO-1)

- [ ] 2.1 Add `StoreEdits`, `KnowledgeStore`, its errors in `HostingException`, and the stores over memory and disk. Verify
  with a test for each scenario of "Supply a store that can write", "Refuse edits that are out of date" and "Write only inside
  the knowledge directory", on all three platforms.
- [ ] 2.2 Verify that the edits over a snapshot in memory and a commit on disk give the same next snapshot.

## 3. Hosting library: a new id for a record (REK-2, REK-3)

- [ ] 3.1 Add `former_ids` to the keys of `RecordProfile` and to both registers. Verify that it is not an unknown key.
- [ ] 3.2 Add `RecordEditor` with the plan for the file of the record and for every reference. Verify with a test for each
  scenario of "Plan a new id for a record" and "Change the references to the record", also with CRLF, a fragment in a link, a
  relative and a bundle-rooted link, and two links on one line.
- [ ] 3.3 Add the refusals and the list of mentions. Verify with a test for each scenario of "Refuse a new id that is not safe"
  and "List the mentions that a plan does not change".
- [ ] 3.4 Add the check of the plan in memory. Verify with a test for each scenario of "Check a plan before it is written", and
  with a link definition (`[x]: /0036-….md`) as the form that the editor does not change.
- [ ] 3.5 Update the README with an example that a test runs, and `CHANGELOG.md`. Verify with
  `./mill --ticker false -i ci.lint` and with `publishArtifacts` on all three platforms.

**Pull request 2: the tool and the first prefixes**

## 4. Ids in every command (ID-1, ID-2, ID-3)

- [ ] 4.1 Use the registers in `Intent`, `Decision`, `KbIntent.findAll`, `KbDecision.findAll` and `SuccessorRef`, and delete
  their code for digits. Verify with a test for each scenario of "Accept every form of a record id", with subprocess tests for
  `intent show`, `intent start` and `decision show`.
- [ ] 4.2 Follow a former id in the commands that show, and refuse it in those that change. Verify with a test for each
  scenario of "Find a record by a former id".
- [ ] 4.3 Add `kb intent new --prefix`. Verify with a test for each scenario of "Create an intent with a prefix", and that the
  generated intent index has the prefixed records in order.

## 5. The `kb record rekey` command (REK-1, REK-4)

- [ ] 5.1 Add the command with its preview, `--prefix`, `--id`, `--write` and `--json`. Verify with subprocess tests for each
  scenario of "Show a new id before it is written" and "Write a new id that is checked".
- [ ] 5.2 Add the search in the tracked files outside `kb/bundles`. Verify with a scratch git repository for each scenario of
  "List the mentions in the rest of the repository", and with a directory that is not a git repository, where the command says
  that it did not search.

## 6. Documentation

- [ ] 6.1 Update `references/commands.md`, `references/decisions.md`, `references/checks.md`, the `kb` and `intent` skills and
  `kb/AGENTS.md`: how to register a prefix, when to use one, and how to give a record a new id. Remove the text that says not
  to register a prefix yet. Verify with `mise run kb:check`.
- [ ] 6.2 Update the capability `knowledge-base-tooling.md`, the log of its bundle and `CHANGELOG.md`. Verify with
  `mise run kb:check`.

## 7. The first prefixes (DAT-1)

- [ ] 7.1 Register `ENG`, `EXT`, `KB`, `RULE` and `UI` in the root index of the intent bundle, with the texts of DAT-1, in a
  commit of its own. Verify with `mise run kb:check`.
- [ ] 7.2 Compare the two files “Local web host and GitHub connection settings” again, and delete the `0035` one when only the
  number, the state and the day are different. Run `kb refresh`. Verify that `kb check` has no new finding.
- [ ] 7.3 Run `kb record rekey 0036-local-web-host-and-github-connection-settings --prefix UI --write` and `kb refresh`, in a
  commit of its own. Correct the references that the command marks as broken. Put the output of the command in the pull
  request. Verify that `kb intent check` reports no `intent-duplicate-id`.
- [ ] 7.4 Run `mise run kb:sync`, `mise run openspec:verify` and the lint, and verify that all pass. The jobs of the pull
  request run the rest.

## Workflow follow-up

- Follow AGENTS.md for review, pull request, archive and tracker closure.
