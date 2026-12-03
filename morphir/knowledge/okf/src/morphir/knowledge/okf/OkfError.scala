package morphir.knowledge.okf

import kyo.*
import morphir.langkit.markdown.MdParseError

/** A failure while parsing an OKF document or bundle, or while building a value that the library checks. */
enum OkfError derives CanEqual:

  /**
   * The frontmatter block is not a YAML mapping (OKF v0.3 §4). `path` is absent when only the text was parsed.
   *
   * @param line
   *   the line of the problem, counted from 1 in the file, or in the text when only the text was parsed. Not every
   *   problem has one.
   */
  case InvalidFrontmatter(message: String, path: Maybe[String] = Absent, line: Maybe[Int] = Absent)
  case Markdown(error: MdParseError)

  /** A text that is not a [[BundleLabel]]. */
  case InvalidLabel(text: String)

  /** A text that is not a [[StorePath]], because it climbs above the root of the store. */
  case InvalidStorePath(text: String)

  /** Two bundles of one [[Knowledge]] have the same label. */
  case DuplicateLabel(label: BundleLabel)

  /** The root of the bundle `inner` is the root of the bundle `outer`, or is inside it. */
  case NestedRoots(outer: BundleLabel, inner: BundleLabel)

  /** A number of steps that is not a [[RelatedDepth]]. */
  case InvalidDepth(steps: Int)

  /** A text that is not a [[RuleName]]. */
  case InvalidRuleName(text: String)

  /** A text that is not a [[FieldKey]]. */
  case InvalidFieldKey(text: String)

  /** A text that is not an [[IdPrefix]]. */
  case InvalidIdPrefix(text: String)

  /** A [[Register]] whose parts do not agree. */
  case InvalidRegister(register: String, problem: String)

  /** A blank text, which is not a [[PackOrigin]]. */
  case InvalidPackOrigin(text: String)

  /** The error as one clause, for a person to read. */
  def show: String =
    this match
      case InvalidFrontmatter(message, _, _)  => message
      case Markdown(error)                    => error.message
      case InvalidLabel(text)                 => s"`$text` is not a bundle label"
      case InvalidStorePath(text)             => s"`$text` is above the root of the store"
      case DuplicateLabel(label)              => s"two bundles have the label `${label.value}`"
      case NestedRoots(outer, inner)          => s"the bundle `${inner.value}` is inside the bundle `${outer.value}`"
      case InvalidDepth(steps)                => s"a depth is 1 or more, and $steps is not"
      case InvalidRuleName(text)              => s"`$text` is not a rule name in kebab case"
      case InvalidFieldKey(text)              => s"`$text` is not a frontmatter key"
      case InvalidIdPrefix(text)              => s"`$text` is not a prefix of a record id"
      case InvalidRegister(register, problem) => s"the register `$register` is not valid: $problem"
      case InvalidPackOrigin(text)            => s"`$text` is blank and not the path of a rule pack"
