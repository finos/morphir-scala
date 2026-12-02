package morphir.knowledge.okf

/**
 * A frontmatter value that does not have the shape OKF defines. The document stays readable, and its bundle stays
 * conformant (OKF v0.3 §11.2).
 */
enum OkfWarning derives CanEqual:

  /** The `sources` entry at `index`, counted from 0 as written, has no `resource`, which §5.1 requires. */
  case SourceWithoutResource(index: Int)

  /**
   * The value at `key`, for example `title` or `tags[1]`, is a list or a mapping where OKF defines a single value.
   *
   * The key reads as absent, except `status` and `stale_after`. An absent one means stable and fresh, so those two keep
   * the text of the value, as [[Status.Other]] and [[StaleAfter.Malformed]].
   */
  case UnexpectedShape(key: String)
