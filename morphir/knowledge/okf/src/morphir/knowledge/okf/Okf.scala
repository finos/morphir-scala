package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.Engine
import morphir.langkit.markdown.{MdExtension, MdProfile}

/**
 * The Markdown dialect of OKF v0.3, and the validation of OKF knowledge.
 *
 * A validation run gives the findings of the rule sets of the caller and of the profiles, and the findings of the run
 * itself:
 *   - `rule-failed` (error): the check of a rule threw an exception. The other rules run.
 *   - `profile-invalid` (error): a part of a profile failed. See [[ProfileFailure]].
 *   - `profile-conflict` (error): two profiles define one frontmatter key differently.
 *   - `validation-config-unknown-rule` (warning): the configuration names a rule that no active rule set has.
 *   - `rule-pack-invalid` (error): a [[RulePack]] does not parse. See [[PackLoad.profile]].
 *
 * The configuration applies to those names as to any other rule. A run with a [[RulePlan]] also gives the findings of
 * the merge. To get the failures of a profile's [[Profile.treatsAsAsset]] too, load the bundles with [[Bundle.load]],
 * which keeps them in the bundle.
 */
object Okf:

  /**
   * The Markdown dialect of a concept body: CommonMark with GFM tables and footnotes, behind a YAML frontmatter fence
   * (§4.2). OKF asks producers not to depend on other extensions, so none is enabled. [[Concept.parse]] uses it.
   */
  val markdownProfile: MdProfile =
    MdProfile.commonmark.withYamlFrontmatter.withExtensions(Set(MdExtension.Tables, MdExtension.Footnotes))

  /** Runs the rule sets over the knowledge at the instant that Kyo's `Clock` gives. It reads the clock one time. */
  def validate(
      knowledge: Knowledge,
      ruleSets: Chunk[RuleSet],
      config: ValidationConfig = ValidationConfig.empty,
      profiles: Chunk[Profile] = Chunk.empty
  )(using Frame): Report < Sync =
    Clock.now.map(now => validateAt(now, knowledge, ruleSets, config, profiles))

  /** Runs the rule sets over the knowledge at a given instant. */
  def validateAt(
      now: Instant,
      knowledge: Knowledge,
      ruleSets: Chunk[RuleSet],
      config: ValidationConfig = ValidationConfig.empty,
      profiles: Chunk[Profile] = Chunk.empty
  ): Report =
    Engine.run(now, knowledge, ruleSets, config, profiles)

  /** Runs a plan over the knowledge at the instant that Kyo's `Clock` gives. It reads the clock one time. */
  def validate(knowledge: Knowledge, plan: RulePlan)(using Frame): Report < Sync =
    Clock.now.map(now => validateAt(now, knowledge, plan))

  /**
   * Runs a plan over the knowledge at a given instant. The report has the findings of the merge too. The plan has the
   * configuration and the profiles.
   */
  def validateAt(now: Instant, knowledge: Knowledge, plan: RulePlan): Report = Engine.run(now, knowledge, plan)
