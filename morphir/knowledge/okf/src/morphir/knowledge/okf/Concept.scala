package morphir.knowledge.okf

import kyo.*
import morphir.langkit.markdown.{MD, MdNode, MdProfile, YamlDocText}

/**
 * One markdown file inside an OKF bundle: frontmatter plus a parsed body (OKF v0.3 §4).
 *
 * The name covers every such file. `kind` says whether OKF calls it a concept (§3.2) or something else, such as an
 * index.
 *
 * @param warnings
 *   the frontmatter values that do not have the shape OKF defines (§11.2)
 * @param lines
 *   where the lines of the file start, which [[Concept.lineOf]] needs
 */
final case class Concept(
    path: String,
    frontmatter: Frontmatter,
    body: MdNode.Root,
    kind: DocKind = DocKind.Concept,
    hasFrontmatterBlock: Boolean = false,
    warnings: Chunk[OkfWarning] = Chunk.empty,
    lines: LineIndex = LineIndex.empty
) derives CanEqual:

  /** The status, where an absent one is [[Status.Stable]] (§5.4). */
  def effectiveStatus: Status = frontmatter.status.getOrElse(Status.Stable)

  /** Whether a filter to current knowledge keeps the concept (§5.4). */
  def isCurrent: Boolean = effectiveStatus.isCurrent

  /** Whether the content must be checked again at `now` (§5.5). A malformed `stale_after` is always stale. */
  def isStale(now: Instant): Boolean = frontmatter.staleAfter.exists(_.isStale(now))

  /** The line of the file, counted from 1 and frontmatter included, that holds the character at `offset`. */
  def lineOf(offset: Int): Int = lines.lineOf(offset)

  /** The text between the frontmatter fences, so that a writer can keep the values that it does not change (§4). */
  def frontmatterText: Maybe[YamlDocText] =
    body.frontmatter.map { case MdNode.FrontMatter.Yaml(value, _) => value }

object Concept:

  /**
   * OKF documents carry a leading YAML fence, so the parse that reads them recognizes one.
   *
   * Where the fence ends is a syntax question, and the parser answers it: okf reads `Root.frontmatter` and decodes the
   * raw value it finds there. Owning the split here duplicated a parsing concern and left every body span measured from
   * a stripped string rather than from the file.
   */
  private val profile: MdProfile = MdProfile.commonmark.withYamlFrontmatter

  def parse(path: String, source: String): Result[OkfError, Concept] =
    markdown(source).flatMap { document =>
      document.frontmatter match
        case Absent =>
          val kind = DocKind.classify(path, Frontmatter.empty)
          Result.succeed(Concept(path, Frontmatter.empty, document, kind, lines = LineIndex.of(source)))
        case Present(MdNode.FrontMatter.Yaml(value, _)) =>
          frontmatter(path, value.unwrap).map { decoded =>
            val kind = DocKind.classify(path, decoded.frontmatter)
            Concept(
              path,
              decoded.frontmatter,
              document,
              kind,
              hasFrontmatterBlock = true,
              decoded.warnings,
              LineIndex.of(source)
            )
          }
    }

  private def frontmatter(path: String, raw: String): Result[OkfError, Frontmatter.Decoded] =
    Frontmatter.decode(raw).mapFailure {
      case OkfError.InvalidFrontmatter(message, _) => OkfError.InvalidFrontmatter(message, Present(path))
      case other                                   => other
    }

  private def markdown(source: String): Result[OkfError, MdNode.Root] =
    MD.parser.parse(source)(using profile) match
      case Result.Success(doc) => Result.succeed(doc)
      case Result.Failure(err) => Result.fail(OkfError.Markdown(err))
      case Result.Panic(err)   => Result.Panic(err)
