# Proposal

## Why

After `okf-0-3-support`, `morphir.knowledge.okf` can read one bundle, but it cannot answer the questions people ask of
a knowledge base. Which concepts link to this one? Which links are broken? Which concepts does nothing link to? Does
this bundle conform to OKF v0.3, and does it follow our own rules? Today the only answers are in the `kb` skill, a
separate JVM script with rules that no other consumer can reuse or extend.

`moonrockz/mission-control` (v0.3.0, `pkgs/okf`) already defines a model for this that has been through review and
use:

- traversal over a set of bundles
- validation that reports typed, ordered findings
- rules that plug in as code (profiles and rule sets) or as data (YAML rule packs with layered policy)

Matching that model gives Morphir's Scala, Scala.js and Scala Native consumers the same behavior, with the same rule
names and the same pack format. A pack written for one implementation then runs on the other.

## What Changes

**Traversal**

- A `Knowledge` value holds a set of bundles, each with a label, plus stray Markdown files that belong to no bundle.
  Documents are addressed by a `DocKey`: the bundle label and the bundle path.
- Link extraction from concept bodies, with line numbers. Each link is classified as external, anchor, bundle-rooted
  or relative, and resolved with OKF v0.3 §6, including the visible escape above the bundle root.
- A link graph over body links, OKF path fields and profile relations. It answers outbound links, backlinks, broken
  links, orphans and related documents (by depth and direction, across bundles), and follows supersession chains
  without looping.

**Validation**

- `validate` runs rule sets over a `Knowledge` value and returns a `Report`. Each finding has a severity, a
  kebab-case rule name, a typed subject, an optional line, a message and an optional hint. Findings are always in the
  same order.
- Built-in rule sets: OKF v0.3 conformance, and advisory rules for the fields this library models. The rule names are
  mission-control's.
- `ValidationConfig` overrides severities and turns rules off. It reports a name that no rule defines. A `Report` can
  count, decide pass or fail (strict or not), be restricted to a set of documents, and merge with other reports.
- The current time comes from Kyo's `Clock` effect, so tests can fix it.

**Pluggable rules**

- In code: a `Rule` is a name, a default severity and a pure function from a validation context to issues. A
  `RuleSet` groups rules. A `Profile` contributes vocabulary, bundle configuration keys, asset classification, extra
  graph relations, rule sets and severities. Profiles compose, conflicts are reported, and a profile or rule that
  fails gives a finding instead of stopping the run.
- As data: YAML rule packs in mission-control's format:
  - selectors and five check kinds (`require`, `one-of`, `links`, `unique`, `section`)
  - vocabulary
  - `replaces`
  - test cases with fixtures

  Packs merge in layers: the policy root, then bundle layers, then the command line. A more specific layer can only
  make rules stricter, unless the policy root marks a rule overridable. A pack that does not parse gives a
  `rule-pack-invalid` finding, and the other packs still run.

**Not in this change**

- mission-control's registers, record IDs, state transitions, templates and typed reference fields.
- Trust-family and Attested Computation rules.
- Filesystem loading.
- Moving `kb check` onto this engine. That needs registers, so it is a later change with its own beads issue.

## Capabilities

### New Capabilities

- `okf-traversal`: how a set of OKF bundles is addressed and walked: documents and keys, link extraction,
  classification and resolution, the link graph, orphans, related documents and supersession chains.
- `okf-validation`: how OKF knowledge is validated: findings and their order, rules, rule sets and profiles, built-in
  conformance and advisory rule sets, configuration, reports and the clock.
- `okf-rule-packs`: YAML rule packs: format, parsing errors, selectors and checks, packs as profiles, layered merging
  with override policy, and pack test cases.

### Modified Capabilities

None. `okf-consumption` (from `okf-0-3-support`) keeps its requirements, and this change builds on them.

## Tracking

Beads issue `morphir-vve`. It depends on `morphir-kvu` (`okf-0-3-support`).

## Impact

- Code: `morphir/knowledge/okf` on JVM, JS and Native. It gets new public types in `morphir.knowledge.okf`, and its
  machinery goes in `morphir.knowledge.okf.internal`. No new artifact. No other module changes.
- Dependencies: none new. Packs use the `kyo-schema-yaml` decoding that `okf-0-3-support` introduces, and `Clock`
  comes from `kyo-core`.
- Compatibility: additive to the API that `okf-0-3-support` leaves (a new `Bundle.load`, and a defaulted
  `Bundle.profileFailures` field, which is not binary-compatible). Rule names, finding subjects and the pack format
  follow mission-control v0.3.0. A parity suite, ported from mission-control's 34 rule-pack tests, pins the pack
  behavior. The four upstream OKF v0.3 sample bundles pin conformance.
- Order: implement after `okf-0-3-support`. Link and citation rules need its `OkfPath` resolver, its footnote support
  and its bundle shape.
