package morphir.knowledge.okf.internal

import kyo.*

/** Finds the lines of the keys of a YAML mapping, which the decoded values do not keep. */
private[okf] object KeyLines:

  /** The line of each top-level key, counted from 1 in `raw`. The last of two equal keys counts. */
  def read(raw: String): Map[String, Int] =
    Yaml.parse(raw) match
      case Result.Success(Yaml.Node.Mapping(entries, _)) =>
        entries.collect {
          case (Yaml.Node.Scalar(key, meta), _) if isAt(raw, key, meta.mark.index) => (key, meta.mark.line)
        }.toMap
      case _ => Map.empty

  /**
   * Whether `key` is at `index`. Kyo 1.0.0-RC7 gives every node of a flow mapping the position after the mapping, and a
   * wrong line is worse than none.
   */
  private def isAt(raw: String, key: String, index: Int): Boolean =
    raw.startsWith(key, index) || raw.startsWith("\"", index) || raw.startsWith("'", index)
