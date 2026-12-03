package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.{FieldValues, KeyLines, MarkdownText, YamlValue}
import morphir.langkit.markdown.{MD, MdNode, YamlDocText}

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

  /** Every footnote reference in the body, in source order, with the source it cites (§5.1). */
  def citations: Chunk[Citation] =
    MarkdownText.descendants(body).collect { case reference: MdNode.FootnoteReference =>
      val source = Maybe.fromOption(frontmatter.sources.find(_.id.contains(reference.label)))
      Citation(reference.label, reference.span.map(span => lineOf(span.offset)), source)
    }

  /** The sources that the body cites, each once, in order of first reference. */
  def citedSources: Chunk[SourceRef] = citations.flatMap(_.source.toChunk).distinct

  /**
   * The line of the file that holds a top-level frontmatter key. When the key is there twice, it is the line of the
   * second one, whose value counts. It is absent when the frontmatter is written as one flow mapping (`{ type: Table
   * }`).
   */
  def lineOfKey(key: String): Maybe[Int] = Maybe.fromOption(keyLines.get(key))

  private lazy val keyLines: Map[String, Int] =
    frontmatterText.map(text => KeyLines.read(text.unwrap)).getOrElse(Map.empty).map((key, line) =>
      (key, Concept.lineInFile(line))
    )

  /**
   * The text of a top-level frontmatter key as written, or the texts in its list, whether OKF defines the key or not.
   *
   * `created: 2026-07-28` gives `2026-07-28`, and `supersedes: [0002]` gives `0002`. A null value, an empty text and an
   * absent key give no text. A mapping, and a list in a list, has none.
   */
  def texts(key: FieldKey): Chunk[String] = FieldValues.texts(this, key)

  /** Every top-level frontmatter key with its value as written, for a rule that names the key. */
  private[okf] lazy val fields: Map[String, YamlValue] = FieldValues.read(this)

  /**
   * The links of the body in document order: inline links, reference-style links and autolinks (OKF v0.3 §6.1). Images
   * and text in code are not links.
   */
  lazy val links: Chunk[Link] =
    MarkdownText.descendants(body).collect { case link @ MdNode.Link(url, _, children, _) =>
      Link(MarkdownText.plain(children), url, link.span.map(span => lineOf(span.offset)))
    }

  /** The text between the frontmatter fences, so that a writer can keep the values that it does not change (§4). */
  def frontmatterText: Maybe[YamlDocText] =
    body.frontmatter.map { case MdNode.FrontMatter.Yaml(value, _) => value }

object Concept:

  /**
   * Reads one document in the OKF dialect, [[Okf.markdownProfile]].
   *
   * Where the frontmatter fence ends is a syntax question, and the Markdown parser answers it: okf decodes the raw
   * value it finds in `Root.frontmatter`. Owning the split here duplicated a parsing concern and left every body span
   * measured from a stripped string rather than from the file.
   */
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

  /** The frontmatter text starts on the second line of the file, after the opening fence. */
  private def lineInFile(lineInFrontmatter: Int): Int = lineInFrontmatter + 1

  private def frontmatter(path: String, raw: String): Result[OkfError, Frontmatter.Decoded] =
    Frontmatter.decode(raw).mapFailure {
      case OkfError.InvalidFrontmatter(message, _, line) =>
        OkfError.InvalidFrontmatter(message, Present(path), line.map(lineInFile))
      case other => other
    }

  private def markdown(source: String): Result[OkfError, MdNode.Root] =
    MD.parser.parse(source)(using Okf.markdownProfile) match
      case Result.Success(doc) => Result.succeed(doc)
      case Result.Failure(err) => Result.fail(OkfError.Markdown(err))
      case Result.Panic(err)   => Result.Panic(err)
