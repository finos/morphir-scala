package morphir.knowledge.okf

import kyo.*
import morphir.langkit.markdown.MdParseError

/** A failure while parsing an OKF document or bundle. */
enum OkfError derives CanEqual:

  /** The frontmatter block is not a YAML mapping (OKF v0.3 §4). `path` is absent when only the text was parsed. */
  case InvalidFrontmatter(message: String, path: Maybe[String] = Absent)
  case Markdown(error: MdParseError)
  case MissingBundleIndex
