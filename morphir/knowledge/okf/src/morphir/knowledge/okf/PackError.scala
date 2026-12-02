package morphir.knowledge.okf

import kyo.*

/**
 * Why a text is not a [[RulePack]].
 *
 * @param line
 *   the line of the key or the value that is wrong, counted from 1. For something that is missing, it is the line where
 *   the mapping that needs it starts.
 */
final case class PackError(line: Int, problem: PackProblem) derives CanEqual:

  /** The problem and its line, for a person to read. */
  def show: String = s"line $line: ${problem.show}"

/** A rule of the pack format that a text breaks. mission-control has the same cases and the same messages. */
enum PackProblem derives CanEqual:

  /** The text is not one YAML document without aliases. */
  case InvalidYaml(message: String)

  /** The text has no content. */
  case Empty

  /** The value of a key has another shape, for example a text where the format has a list. */
  case WrongShape(key: String, expected: String)

  /** The format does not define the key at this place. */
  case UnknownKey(key: String)

  /** The mapping does not have a key that it must have. */
  case MissingKey(key: String)

  /** The value of the key is empty or has only spaces. */
  case BlankText(key: String)

  /** A text that is not a [[RuleName]]. */
  case InvalidRuleName(text: String)

  /** A second rule of the pack has this name. */
  case DuplicateRule(rule: RuleName)

  /** A severity other than `error`, `warn` and `info`. */
  case InvalidSeverity(text: String)

  /** A text that is not a [[FieldKey]]. */
  case InvalidFieldKey(text: String)

  /** The value of a selector key is not valid, for example a `bundle` that is not a [[BundleLabel]]. */
  case InvalidSelectorValue(key: String, value: String)

  /** The rule checks nothing. */
  case NoCheck(rule: RuleName)

  /** The rule has more than one check. `checks` holds their keys. */
  case SeveralChecks(rule: RuleName, checks: Chunk[String])

  /** The rule has only one of `field` and `one-of`. */
  case IncompleteOneOf(rule: RuleName)

  /** A number that is not a whole number from 0 to 999999999. */
  case InvalidCount(key: String, text: String)

  /** The rule has a `min` that is more than its `max`. */
  case InvalidRange(rule: RuleName)

  /** The path of an expected finding leaves its bundle, or names no file. */
  case InvalidBundlePath(text: String)

  /** The caller could not read the file of the pack. The library itself never gives this, because it reads no files. */
  case Unreadable(reason: String)

  /** The problem as one clause, for a person to read. */
  def show: String =
    this match
      case InvalidYaml(message)             => s"the text is not YAML: $message"
      case Empty                            => "the pack is empty"
      case WrongShape(key, expected)        => s"`$key` must be $expected"
      case UnknownKey(key)                  => s"the key `$key` is not part of the rule pack format"
      case MissingKey(key)                  => s"the key `$key` is missing"
      case BlankText(key)                   => s"`$key` must not be blank"
      case InvalidRuleName(text)            => s"`$text` is not a rule name in kebab case"
      case DuplicateRule(rule)              => s"the rule `${rule.value}` is defined two times"
      case InvalidSeverity(text)            => s"`$text` is not error, warn or info"
      case InvalidFieldKey(text)            => s"`$text` is not a frontmatter key"
      case InvalidSelectorValue(key, value) => s"`$value` is not a valid `$key`"
      case NoCheck(rule)                    =>
        s"the rule `${rule.value}` has no check (require, one-of, links, unique or section)"
      case SeveralChecks(rule, checks) =>
        s"the rule `${rule.value}` has more than one check: ${checks.mkString(", ")}"
      case IncompleteOneOf(rule)   => s"the rule `${rule.value}` must give both `field` and `one-of`"
      case InvalidCount(key, text) => s"`$key` must be a whole number from 0, not `$text`"
      case InvalidRange(rule)      => s"the rule `${rule.value}` has `min` greater than `max`"
      case InvalidBundlePath(text) => s"`$text` is not a bundle path"
      case Unreadable(reason)      => s"the pack file cannot be read: $reason"
