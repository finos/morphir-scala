package morphir.knowledge.okf

import morphir.knowledge.okf.internal.ConformanceRules

/** The rule sets that the library ships. Their rules have the names and the default severities of mission-control. */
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
