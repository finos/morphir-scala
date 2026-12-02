package morphir.knowledge.okf

import kyo.*
import kyo.schema.*
import morphir.knowledge.okf.internal.FrontmatterReader

/** A provenance entry from the `sources` frontmatter family (OKF v0.3 §5.1). */
final case class SourceRef(
    id: Maybe[String] = Absent,
    resource: String,
    title: Maybe[String] = Absent
) derives CanEqual, Schema

/**
 * Parsed OKF frontmatter (v0.3 §4.1 and §5). Accessors are permissive: a missing field is [[kyo.Absent]], so a later
 * check can report every problem instead of failing on the first.
 *
 * @param supersededBy
 *   the path of the concept that replaces this one, as written (§5.4). [[OkfPath.resolve]] resolves it.
 * @param okfVersion
 *   bundle metadata, like `license`. It has a meaning only in the bundle-root `index.md` (§8.1).
 * @param extensions
 *   every top-level key that the other fields do not model, whether OKF defines it or a producer added it. A null
 *   value, an empty string and an empty list are the same as an absent key (§11.2), so they are not here.
 */
final case class Frontmatter(
    `type`: Maybe[String] = Absent,
    title: Maybe[String] = Absent,
    description: Maybe[String] = Absent,
    resource: Maybe[String] = Absent,
    status: Maybe[Status] = Absent,
    supersededBy: Maybe[String] = Absent,
    staleAfter: Maybe[StaleAfter] = Absent,
    okfVersion: Maybe[String] = Absent,
    license: Maybe[String] = Absent,
    tags: Chunk[String] = Chunk.empty,
    sources: Chunk[SourceRef] = Chunk.empty,
    extensions: Map[String, Structure.Value] = Map.empty
) derives CanEqual

object Frontmatter:

  /** Frontmatter with a warning for each value that does not have the shape OKF defines. */
  final case class Decoded(frontmatter: Frontmatter, warnings: Chunk[OkfWarning] = Chunk.empty) derives CanEqual

  val empty: Frontmatter = Frontmatter()

  /** Reads the text between the frontmatter fences. It fails only when the text is not a YAML mapping. */
  def decode(raw: String): Result[OkfError, Decoded] = FrontmatterReader.read(raw)

  /** Like [[decode]], without the warnings. */
  def parse(raw: String): Result[OkfError, Frontmatter] = decode(raw).map(_.frontmatter)
