package morphir.knowledge.okf

import kyo.*
import morphir.langkit.markdown.MdParseError

/** A failure while parsing an OKF document or bundle, or while building a value that the library checks. */
enum OkfError derives CanEqual:

  /** The frontmatter block is not a YAML mapping (OKF v0.3 §4). `path` is absent when only the text was parsed. */
  case InvalidFrontmatter(message: String, path: Maybe[String] = Absent)
  case Markdown(error: MdParseError)

  /** A text that is not a [[BundleLabel]]. */
  case InvalidLabel(text: String)

  /** A text that is not a [[StorePath]], because it climbs above the root of the store. */
  case InvalidStorePath(text: String)

  /** Two bundles of one [[Knowledge]] have the same label. */
  case DuplicateLabel(label: BundleLabel)

  /** The root of the bundle `inner` is the root of the bundle `outer`, or is inside it. */
  case NestedRoots(outer: BundleLabel, inner: BundleLabel)
