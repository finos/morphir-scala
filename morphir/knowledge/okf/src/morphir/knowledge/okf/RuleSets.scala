package morphir.knowledge.okf

import morphir.knowledge.okf.internal.{BundleRules, ConformanceRules, DocumentRules, LinkRules}

/**
 * The rule sets that the library ships. Their rules have the names and the default severities of mission-control, which
 * has no `frontmatter-duplicate-key`.
 */
object RuleSets:

  /**
   * Whether a bundle conforms to OKF v0.3 (§11.1). Every rule is an error:
   *   - `frontmatter-invalid`: a `.md` file has a frontmatter block that is not a YAML mapping, or cannot be read at
   *     all.
   *   - `subindex-has-frontmatter`: an `index.md` below the bundle root has frontmatter.
   *   - `log-has-frontmatter`: a `log.md` has frontmatter.
   *   - `log-undated-section`: a second-level heading of a `log.md` is not a real `YYYY-MM-DD` date.
   *
   * It does not check that the body of an index has the sections of §8. mission-control does not check that either.
   */
  val okfV03Conformance: RuleSet = RuleSet("okf-v0.3", ConformanceRules.rules)

  /**
   * What a person should look at in a bundle that can conform all the same. A rule is a warning unless it says
   * otherwise. Lines in the same list belong together.
   *
   * Documents:
   *   - `markdown-not-concept`: a `.md` file has no non-empty `type`, so it is not a concept (§3.2).
   *   - `concept-missing-title`, `concept-missing-description`: a concept has no `title` or no `description` (§4.1).
   *   - `status-unknown`: the `status` is not `draft`, `stable` or `deprecated` (§5.4).
   *   - `stale-after-passed`, `stale-after-malformed`: the instant of `stale_after` has passed, or cannot be read
   *     (§5.5).
   *   - `superseded-by-not-deprecated`: `superseded_by` without `status: deprecated` (§5.4).
   *   - `duplicate-title`: an earlier concept of the bundle has the same title, without letter case.
   *   - `frontmatter-duplicate-key`: a frontmatter mapping has a key more than one time, at any level. The last value
   *     counts (§4). Every readable document is checked, and not only the concepts.
   *   - `frontmatter-unknown-key` (information): neither OKF nor a profile defines the key, and it does not start with
   *     `x-`.
   *
   * Links and sources:
   *   - `link-broken`: nothing in the [[Knowledge]] is at the destination of a link.
   *   - `link-escapes-bundle`: a destination that starts with `/` leaves the bundle. A relative one is allowed to.
   *   - `path-field-v02-fallback`: a path field resolves only from the bundle root (§12.1).
   *   - `citation-unresolved`: the label of a footnote is not the `id` of a `sources` entry (§5.1). A footnote that is
   *     only a note gives this too; turn the rule off for a bundle that uses them.
   *   - `source-incomplete`: a `sources` entry has no `resource` (§5.1).
   *   - `source-duplicate-id`: two `sources` entries have the same `id`.
   *
   * Bundles:
   *   - `concept-not-indexed`: the bundle has an index, and no index of it has an entry for the concept (§8).
   *   - `index-description-drift`: the text of an index entry is not the `description` of its concept. Markup, letter
   *     case, spacing and a full stop at the end do not count.
   *   - `license-invalid`: the `license` is not an SPDX expression and not a file of the bundle (§8.1).
   *   - `okf-version-unknown` (information): the library does not know the `okf_version`.
   *   - `log-not-newest-first`: a section of a `log.md` is after an older one (§9).
   *   - `stray-markdown`: a stray of the [[Knowledge]].
   */
  val advisory: RuleSet = RuleSet("okf-advisory", DocumentRules.rules ++ LinkRules.rules ++ BundleRules.rules)
