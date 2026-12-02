# Tasks

Tracking: beads `morphir-vve`, which depends on `morphir-kvu`. Start only after `okf-0-3-support` groups 1 to 3 are
done. Design references (`TRV-1`, `VAL-1`, `PACK-2`, `X-1`, …) point to [design.html](design.html). Each group is
one reviewable slice, and each is green on its own. Unless a task says otherwise, verify with
`./mill morphir.knowledge.okf.{jvm,js,native}.test`.

## 1. Traversal (TRV-1, TRV-2, TRV-3)

- [x] 1.1 Add `BundleLabel`, `StorePath`, `DocKey`, `Placed` and `Knowledge`. `apply` fails on a duplicate label or on
  nested roots. Add `bundleAt` and `document`, and carry each bundle's invalid documents. Verify with tests for both
  scenarios under "Address documents by bundle and path", and a nested-root case.
- [x] 1.2 Add the line index and `Concept.lineOf`, and link extraction over the AST with classification, resolution
  (fragment and query stripped, percent-decoded) and the escape flag. Verify with tests for every scenario under
  "Extract links with lines", "Classify and resolve link destinations" and "Keep escapes visible".
- [x] 1.3 Add `Edge` (with the path-field `resolution`), `EdgeKind`, `Target` and `Graph.build`, with `outbound`,
  `backlinks`, `broken`, `brokenLinksTo` and `orphans(countIndexLinks)`:
  - path-field edges only to concepts of the same bundle, through `OkfPath.resolve`
  - profile relations, tested with a stub profile
  - orphans exclude self-links

  Verify with tests for every scenario under "Build the link graph", "Keep broken links in the graph" and "Report
  orphans", run over the spec's running example as one fixture.
- [x] 1.4 Add `RelatedDepth`, `LinkDirection` and `Graph.related`, a `@tailrec` breadth-first walk, plus
  `Graph.supersession` (`NotDeprecated`, `Current`, `Cycle`, `Broken`). Verify with tests for every scenario under
  "Walk related documents" and "Follow supersession chains". Include an index document in the walk: it is added but
  not expanded.
- [x] 1.5 Write scaladoc for every public traversal type, citing OKF v0.3 §6 and mission-control's names. Verify with
  `./mill --ticker false -i ci.lint`, and with the `private[okf]` probe from the langkit CONTRIBUTING guide, which must
  fail to compile against `internal`.

## 2. Validation engine and built-in rules (VAL-1, VAL-2, VAL-3, VAL-4)

- [x] 2.1 Add `RuleName`, `Severity`, `FindingSubject`, `Issue`, `Finding` (with its `Ordering`), `Rule`, `RuleSet`,
  `ValidationContext`, `ValidationConfig`, `Report` (`count`, `fails(strict)`, `restrict`, `merge`), `Okf.validateAt`,
  and `Okf.validate`, which reads `Clock.now`. Verify with tests for:
  - "Report typed findings"
  - "Order findings deterministically"
  - "Rule names are kebab case"
  - "Rules are pure functions over a context"
  - "Configure severities and disabled rules"
  - "Summarize, restrict and merge reports"
  - "Take the time from the clock effect", using `Clock.withTimeControl`
- [x] 2.2 Add the `Profile` trait with the hook timing of VAL-3. Add `ProfileFailure`, the `profileFailures` field
  (defaulted) on `Bundle`, and `Bundle.load(slug, files, assetPaths, profiles)`, leaving `Bundle.parse` unchanged. Add
  `profile-invalid`, `profile-conflict` and `rule-failed`. Verify with tests for every scenario under "Isolate failing
  rules and profiles" (including "Asset classifier throws while loading") and "Compose profiles". Add a test that the
  old `Bundle.parse` call sites compile unchanged.
- [x] 2.3 Add `RuleSets.okfV03Conformance`, with `frontmatter-invalid` reading the bundles' invalid documents. Verify
  with tests for:
  - each scenario under "Ship OKF v0.3 conformance rules", one per rule name, including "Malformed frontmatter next
    to valid concepts"
  - each tolerated case: missing `type`, unknown key, unknown type, broken link, and a missing `index.md`
  - "Prose-only root index" under "Match mission-control's conformance scope"
- [x] 2.4 Add `RuleSets.advisory` with the 21 rule names and default severities from the spec. `citation-unresolved`
  reads `Concept.citations`, and `path-field-v02-fallback` uses the resolver
  that the graph uses. Verify with one
  test per rule name that triggers it and one that does not, and with each scenario under "Ship advisory document
  rules", "Ship advisory link and source rules" and "Ship advisory bundle rules".
- [x] 2.5 Add to the module README:
  - the VAL-4 differences table, including the §8 gap
  - the profile hook timing table
  - a short usage example: parse, place, validate, read the report

  Add a `CHANGELOG.md` `### Added` entry for traversal and validation, and a `### Changed` note for the new `Bundle`
  field. Verify with `./mill --ticker false -i ci.lint`, and verify that the README example compiles as a test.

## 3. Rule packs and layers (PACK-1, PACK-2, PACK-3)

- [ ] 3.1 Add `RulePack.parse`, `PackError` and `PackProblem`. Use a strict reader over Kyo's `Yaml.parse`
  nodes. The line is that of the key at fault: from the marks for block mappings, and from an internal locator inside
  flow collections, where the RC7 marks are wrong. Verify with tests for:
  - "Parse rule packs", including "Unknown key in a multiline flow mapping"
  - "Check rule names in packs", where a duplicate name reports the second definition's line
  - "Default rule severity" and "Exactly one check per rule"
  - "Accept mission-control's documented pack format": copy the format example from mission-control v0.3.0
    `pkgs/okf/packs/README.mbt.md`, with a provenance comment
- [ ] 3.2 Compile selectors and the five checks into `Rule`s. `one-of` reports one finding per bad value. Add
  `RulePack.profile` and `PackLoad.read`: an invalid pack gives `rule-pack-invalid` with a pack subject. Verify with
  tests for "Select documents", each scenario of the five check requirements (including "Two bad values in a list"),
  "Run a pack as a profile" and "Keep other packs when one is invalid".
- [ ] 3.3 Add `PolicyLayer`, `Layer`, `RulePlan.merge` (one plan per bundle, plus a default plan), `replaces`, refusal
  of a duplicate rule name, `rule-override-refused` and `rule-disabled`. Scope each bundle-layer rule's selector and
  vocabulary to its bundle before evaluation, and apply bundle-layer severities and disabling to that bundle's
  findings. Verify with tests for:
  - "Merge rule layers", including "Same rule name defined again"
  - every scenario under "Scope bundle-layer rules to their bundle"
  - "Replace rules" and "Explain merge results"
- [ ] 3.4 Add `PackTest`, `PackTest.fixturePath` and `PackTest.compare`: `missing` and `unexpected`, own rules only, an
  absent line matches any line, and matching is one-to-one. Verify with every scenario under "Test packs with their own
  cases", using in-memory fixtures.
- [ ] 3.5 Port mission-control v0.3.0's 34 pack tests (`packs_test`, `checks_test`, `layers_test`, `invalid_test`) as a
  Scala parity suite. Each case cites its source file and test name, and keeps the original's inputs and expected
  results. Verify that the "Parity suite" scenario passes, and list in the pull request description any case that
  cannot be ported, with the reason.
- [ ] 3.6 Document the pack format and layering in the module README, with a link to mission-control's documentation
  for the shared format and a note that the parity suite pins behavior. Extend the `CHANGELOG.md` entry. Verify with
  `./mill --ticker false -i ci.lint`.

## 4. Cross-checks (X-1)

- [x] 4.1 Vendor the four sample bundles of open-knowledge-format at `527e81af` (`bundles/`, without `viz.html`),
  byte-identical, under `morphir/knowledge/okf/test/fixtures/okf-samples/`, with a provenance README. Wire the fixture
  directory:
  - JVM and Native test modules: through `forkEnv`
  - JS test module: mix in `MorphirJSNodeModule`, and pass the directory through `jsEnvConfig`, as `testing.mill`
    does for the markdown harness

  Verify that each file's SHA-256 matches the upstream blob. Verify that a linked test, which reads one fixture file,
  passes on JVM, JS and Native.
- [x] 4.2 Add the "Accept the upstream sample bundles" test, and a snapshot test of their advisory findings that runs
  `validateAt(2026-10-23T00:00:00Z)`. Verify that the conformance report has no error, and that the snapshot is
  committed and reviewed.
- [x] 4.3 Add a size test: a generated 2,000-concept bundle with links goes through `Graph.build` and both rule sets.
  Verify that it completes on the JVM within the module's test timeout, and record the time in the pull request
  description.

## 5. Integration and follow-up

- [ ] 5.1 Run these and verify that all of them pass:
  - `mise run openspec:verify`
  - `mise run lint`
  - `mise run test:jvm`, `mise run test:js` and `mise run test:native`
- [x] 5.2 Record a follow-up to move `kb check` onto the engine. It needs registers, a profile for intent and decision
  records, and a decision on filesystem loading. First resolve the tracking mode with
  `.claude/skills/squire/squire tracking status --quiet`:
  - mode `beads`: open a beads issue linked to `morphir-vve`, and verify that `bd show` lists the dependency
  - any other mode: write the follow-up into the pull request description and the handoff summary, and do not run
    `bd` write commands

## Workflow follow-up

- Follow AGENTS.md for review, the green-CI pull request or pull requests, archive, closure of `morphir-vve` and
  release approval.
- Archive the change after merge with `openspec-archive-change`.
