package morphir.knowledge.okf

import morphir.langkit.markdown.{MdExtension, MdProfile}

/** What the Open Knowledge Format v0.3 says about every document. */
object Okf:

  /**
   * The Markdown dialect of a concept body: CommonMark with GFM tables and footnotes, behind a YAML frontmatter fence
   * (§4.2). OKF asks producers not to depend on other extensions, so none is enabled. [[Concept.parse]] uses it.
   */
  val markdownProfile: MdProfile =
    MdProfile.commonmark.withYamlFrontmatter.withExtensions(Set(MdExtension.Tables, MdExtension.Footnotes))
