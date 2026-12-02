package morphir.knowledge.okf

/** The lifecycle status of a concept (OKF v0.3 §5.4). An absent `status` means [[Stable]]. */
enum Status derives CanEqual:

  /** Not yet reviewed. Possibly incomplete. */
  case Draft

  /** Ready for consumption. */
  case Stable

  /** Kept for links and history. */
  case Deprecated

  /** A value outside the vocabulary, kept as written. It is not [[Stable]]. */
  case Other(text: String)

  /** The value as frontmatter writes it. */
  def raw: String =
    this match
      case Draft       => "draft"
      case Stable      => "stable"
      case Deprecated  => "deprecated"
      case Other(text) => text

  /** Whether a filter to current knowledge keeps the concept. Only [[Stable]] is current. */
  def isCurrent: Boolean = this == Stable

object Status:

  def parse(raw: String): Status =
    raw match
      case "draft"      => Draft
      case "stable"     => Stable
      case "deprecated" => Deprecated
      case other        => Other(other)
