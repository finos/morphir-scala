package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.Engine
import morphir.langkit.markdown.{MdExtension, MdProfile}

/** What the Open Knowledge Format v0.3 says about every document, and the validation of OKF knowledge. */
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
      config: ValidationConfig = ValidationConfig.empty
  )(using Frame): Report < Sync =
    Clock.now.map(now => validateAt(now, knowledge, ruleSets, config))

  /** Runs the rule sets over the knowledge at a given instant. */
  def validateAt(
      now: Instant,
      knowledge: Knowledge,
      ruleSets: Chunk[RuleSet],
      config: ValidationConfig = ValidationConfig.empty
  ): Report =
    Engine.run(now, knowledge, ruleSets, config)
