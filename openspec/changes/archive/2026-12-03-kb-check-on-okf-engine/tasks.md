# Tasks

Tracking: beads `morphir-pmr`. Design references (`BLD-1`, `LIB-1`, `REG-1`, `KB-3`, …) point to
[design.html](design.html). There are three pull requests, and each group is green on its own. Unless a task says
otherwise, verify groups 1 and 2 with `./mill morphir.knowledge.okf.{jvm,js,native}.test`, groups 3 and 4 with
`./mill morphir.knowledge.hosting.{jvm,js,native}.test`, and groups 5 to 7 with `mise run kb:test` and
`mise run kb:check`.

**Pull request 1: the OKF library**

## 1. Library: other paths, texts and duplicate keys (LIB-1, LIB-2, LIB-3)

- [x] 1.1 Add `OtherPaths`, `Knowledge.withOthers` and `Knowledge.pathOf`, and let `LinkTargets` resolve the other paths to
  `Target.Asset` and `Target.Directory`. Verify with a test for each scenario of "Know other paths of the store" and "Give
  the place of a document in the store", and with a test that a set without other paths gives the same edges as before.
- [x] 1.2 Add `RulePlan.profiles`. Verify with a test for "Give the profiles of a plan".
- [x] 1.3 Make `Concept.texts(key)` public over `FieldValues.texts`. Verify with a test for each scenario of "Give the
  text of any frontmatter key as written", on all three platforms.
- [x] 1.4 Add `frontmatter-duplicate-key` to `RuleSets.advisory`, with its scaladoc entry. Verify with a test for each
  scenario of "Report duplicate frontmatter keys", and check that the vendored sample bundles still have no findings.
- [x] 1.5 Update the library README (the example list of rules, and the rows "Link to a file outside the bundles" and
  "Duplicate frontmatter keys" of the differences table) and `CHANGELOG.md`, which says that a duplicate key gives one more
  warning. Verify with `ReadmeTests` and `./mill --ticker false -i ci.lint`.

## 2. Library: registers (REG-1, REG-2, REG-3)

- [x] 2.1 Add `RecordId`, `StateName`, `Register` with `Register.of`, `BundleRecords` and `Record`, with `records` and
  `duplicates`. Verify with a test for each scenario of "Read the concepts of one type as records", "Take record ids from
  file names", "Read states as written" and "Find records that share an id".
- [x] 2.2 Add `IdPrefix`, `Register.prefixesKey`, `RegisteredPrefixes`, `prefixes` and `unregistered`. Verify with a test
  for each scenario of "Read the registered prefixes of a bundle" and "Find records with an unregistered prefix".
- [x] 2.3 Add `RecordReference`, `successor`, `predecessors`, `SupersessionIssue` and `supersessionIssues`. Verify with a
  test for each scenario of "Resolve a successor by path or by id", "Resolve a predecessor by id or by name" and "Report
  supersession problems", with the running example of the specification as the fixture, and with two records that share an
  id.
- [x] 2.4 Add a README section with an example that `ReadmeTests` runs, rows for the differences from mission-control
  (paths, one-way problems, prefixes, no transitions), scaladoc for each public type, and a `CHANGELOG.md` entry.
  Verify with `ReadmeTests` and `./mill --ticker false -i ci.lint`.

**Pull request 2: the hosting library**

## 3. Hosting library: the checks (HOST-1, HOST-2, HOST-3, HOST-5)

- [x] 3.1 Add the module `morphir/knowledge/hosting` for JVM, JS and Native, with `MorphirPublishModule` and a README, and add
  it to the curated module lists in `build.mill` and to their copy in `SquireTests.scala`. Verify with
  `.claude/skills/squire/squire ci policy`, and with `publishArtifacts` on all three platforms.
- [x] 3.2 Add `KnowledgeReader`, `StoreSnapshot`, `HostingException` and the readers over memory and disk, with their layers.
  Verify with a test for each scenario of "Supply readers for memory and disk", "Stay inside the store on disk" and "Fail
  with typed errors", on all three platforms, with the disk tests on Node for Scala.js.
- [x] 3.3 Add the loader from a snapshot and the profiles of a plan to a `Knowledge`, with bundle roots, labels, strays,
  assets and mirrored trees. Verify with a test for each scenario of "Find the bundles of a snapshot", and for the
  classification of a mirrored `index.md`.
- [x] 3.4 Add `CheckPlan`, `MirrorPolicy`, `CheckResult`, `KnowledgeChecks` and the probe for other paths. Verify with a test
  for each scenario of "Read only through the host's reader", "Ask the reader about links that leave the bundles", "Check
  with the plan of the host", "Give the documents with the report" and "Hold mirrored trees to the rules of the host". Use a
  reader that records what it is asked.
- [x] 3.5 Add `SourceHistory`, with the history that knows nothing and the one over git checkouts. Verify with a test for
  each scenario of "Compare pinned sources with the host's history" and "Stay inside the checkouts", with a scratch
  repository on all three platforms, and with a checkout that is a symbolic link.
- [x] 3.6 Link a small Scala.js module without Node modules that checks a knowledge base in memory, run it, and verify the
  scenario "Browser host" with its output. Run it in CI with the Scala.js tests.

## 4. Hosting library: the record profile (HOST-4)

- [x] 4.1 Add `RecordProfile` with the register of decisions, the keys of both registers, every `decision-*` rule,
  `superseded-by-id` and `record-prefix-invalid`. Verify with tests for the decision scenarios of "Keep the rules of the
  registers", "Change three rules of the registers" and "Accept only registered id prefixes", and for "Mirrored record with
  the id of an authored one".
- [x] 4.2 Add the register of intents and every `intent-*` rule, which includes the new `intent-duplicate-id` and
  `intent-prefix-unregistered`. Verify with tests for the intent scenarios of the same three requirements.
- [x] 4.3 Verify both scenarios of "Offer the register rules as a profile", and that neither register, one or both give no
  `profile-conflict` and no `rule-override-refused`.
- [x] 4.4 Write the README examples, which a test compiles and runs as `ReadmeTests` does in `okf`, and the `CHANGELOG.md`
  entry. Verify with `./mill --ticker false -i ci.lint`.

**Pull request 3: the tool**

## 5. Move the tool into the main build (BLD-1, BLD-2)

- [x] 5.1 Before the move, save `kb check --no-provenance --json --now 2026-12-02T12:00:00Z` and
  `kb intent check --json --date 2026-12-02` under `.dev/.sdlc/kb-check-on-engine/`, from the commit that this group
  starts on. Verify that both files parse as JSON.
- [x] 5.2 Move the sources with `git mv` to `tools/kb/src` and `tools/kb/test/src`. Add `tools/package.mill.yaml` and
  `tools/kb/package.mill.yaml`. Remove the `//|` headers, `KbMetaSpec`, the suite registry, and the skill's `mill`,
  `mill.bat`, `.mill-version` and `.gitignore`. Take the Kyo and ujson versions from `Deps`. Verify that
  `./mill tools.kb.jvm.test` passes with every other suite, and that `git log --follow` finds the history of
  `KbCheck.scala`.
- [x] 5.3 Change `kb` and `kb.bat` to run `tools.kb.jvm.run` from the repository root. Verify that both saved reports are
  the same byte for byte, that `kb check --strict` exits with a non-zero code, and that a relative `--out` from another
  directory gives the file that "Read relative options from the repository root" asks for. Check `kb.bat` by reading,
  and say so in the pull request, because there is no Windows job for it.
- [x] 5.4 Apply scalafmt to `tools/kb` in a commit of its own. Verify with `./mill --ticker false -i ci.lint`.
- [x] 5.5 Change `.config/mise/tasks/kb/test` and the `knowledge-base` job of `.github/workflows/ci.yml`, with its
  comments. Verify with `mise run kb:test`, and note the duration of the job in the pull request.
- [x] 5.6 Write Decision Record 0019, "The kb tool is a module of the main build", with `supersedes: ["0002"]`. Give 0002
  `state: Superseded`, `status: deprecated` and `superseded_by`, and change no other part of it. Update
  `SKILL.md`, `references/commands.md`, `knowledge-base-tooling.md`, `continuous-integration.md` and the project structure
  in the root `AGENTS.md`. Verify with `mise run kb:check`.
- [x] 5.7 Write Decision Record 0020, "Hosts share one knowledge hosting library", from HOST-1 and HOST-2. Add 0019 and 0020
  to the index of the bundle. Update the design note `published-library-families.md` and the project structure in the root
  `AGENTS.md` with the new module. Verify with `mise run kb:check`.

## 6. `kb check` on the hosting library (KB-1, KB-2, KB-3, KB-4, KB-5)

- [x] 6.1 Save both reports again, as in 5.1, from the last commit before this group, so that the old and the new checker
  read the same files. Verify that the only differences from 5.1 come from the files that group 5 changed.
- [x] 6.2 Add the profile `kb-policy` with its keys and rules, and the figure rules over the Markdown tree. Verify that the
  existing figure, `README.md` and no-frontmatter tests pass against it, and add one for a fence made of tildes.
- [x] 6.3 Build the `CheckPlan` of `kb check`: the rule sets, the profiles, the severities of the repository,
  `--allow-dangling`, `--now`, and the mirrored trees from each `sync.yaml` with their allow-list. Verify with a test for
  each scenario of "Check with the rules of the OKF library", "Apply the repository's severities", "Accept links to
  repository files", "Hold mirrored documents to a smaller set of rules", "Recognize the v0.3 key set" and "Register
  superseded_by holds a bundle path".
- [x] 6.4 Convert the findings of the library to the finding of the tool, sort them with those of `KbSync.checkFindings`, and
  write the text and JSON output. Verify with a test for each scenario of "Keep the report format", with a sync finding about
  `sync.yaml` and one about a missing asset, and with `--no-provenance` while the lock file is still checked. Run at least
  the exit-code and JSON scenarios through a subprocess.
- [x] 6.5 Switch the `check` command to the new run. Delete the old document, link, bundle, decision and provenance rules, and
  what only they used. Verify that `KbDecisionSpec` passes with its assertions on names and severities unchanged, and that
  there is a test for each row of KB-5. Compare the new report with the one of 6.1 by rule, path and severity: only the
  differences of KB-5 can be there. Put the comparison in the pull request.
- [x] 6.6 Change `KbRefresh` to the library's definition of an index entry. Verify with a test for each scenario of "Repair
  index entries that the check reports".
- [x] 6.7 Update `references/checks.md`: the new rules, the changed ones, and the list for mirrored documents. Verify that
  every rule name that the run can report is in the file, with a test that compares the two.

## 7. `kb intent check` on the hosting library (KB-1, KB-2)

- [x] 7.1 Switch the `intent check` command to a `CheckPlan` with the rules for intents, with `--date` as the start of
  the day in UTC. Delete `KbIntent.check` and the finding code of `Supersession`. Keep `SuccessorRef` and the lookup of
  `Supersession`, because `kb intent supersede` uses them. Verify that the `KbIntentSpec` cases for checks and for edits pass
  with their assertions unchanged, that each scenario of "Check the intents of every intent bundle" has a test, and that the
  report is the same as the one of 6.1 by rule, path and severity, except for four `intent-duplicate-id` warnings (`0035` and
  `0036`).
- [x] 7.2 Update `kb/AGENTS.md`, the `intent` skill and `references/decisions.md` where they describe the checks. Say that
  files under a dot path are not checked. Describe the form of a prefixed id and `record_prefixes`, and say that no bundle
  registers a prefix until the other commands support them. Verify with `mise run kb:check`.

## 8. Integration

- [x] 8.1 Run `kb refresh markdown --add-missing` on a scratch knowledge base with a drifted entry, an entry without text and
  a missing entry, and verify that `kb check` then has no index finding. This is where the old loader and the new one meet.
- [x] 8.2 Run the lint, `mise run kb:sync`, `mise run test:squire` and `mise run openspec:verify`, and verify that all pass.
  The jobs of each pull request run the rest of `mise run ci:local`, and a pull request merges only when they pass.
- [x] 8.3 With the tracking mode from `.claude/skills/squire/squire tracking status --quiet`, record the follow-up that moves
  the other commands to the library's model and removes SnakeYAML and commonmark-java, and the follow-up for prefixed ids
  in the other commands, with `KnowledgeStore` and the `rekey` command (REG-3), and the follow-up for a JSON-RPC process
  with its first consumer (HOST-5). Update `morphir-efm` with the two
  places that REG-2 names. Verify with `bd show`, or with the list in the pull request when the mode is not `beads`.

## Workflow follow-up

- Follow AGENTS.md for review, pull request, archive and tracker closure.
