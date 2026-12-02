package morphir.knowledge.okf

/** What role a markdown file plays inside a bundle (OKF v0.3 §3.1 and §3.2). */
enum DocKind derives CanEqual:
  case RootIndex, SubIndex, Log, Concept

  /** A file such as `README.md`, which has no non-empty `type`. It is not a concept, and it is not an error. */
  case Skipped

object DocKind:

  /**
   * Classifies the `.md` file at a bundle-relative path.
   *
   * The names `index.md` and `log.md` are reserved at every level, whatever frontmatter the file has. Any other file is
   * a concept only when its frontmatter has a non-empty `type`.
   */
  def classify(path: String, frontmatter: Frontmatter): DocKind =
    val segments = path.split('/').filter(_.nonEmpty).toSeq
    segments.lastOption match
      case Some("log.md")                             => DocKind.Log
      case Some("index.md") if segments.length == 1   => DocKind.RootIndex
      case Some("index.md")                           => DocKind.SubIndex
      case _ if frontmatter.`type`.exists(_.nonEmpty) => DocKind.Concept
      case _                                          => DocKind.Skipped
