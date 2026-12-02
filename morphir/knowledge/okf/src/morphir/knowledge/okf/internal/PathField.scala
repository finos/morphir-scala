package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{Bundle, Concept, OkfPath, PathResolution}

/** A path field (OKF v0.3 §6.2) of a concept with its value as written and what it resolves to. */
private[okf] final case class PathField(field: String, value: String, line: Maybe[Int], resolution: PathResolution)
    derives CanEqual

private[okf] object PathField:

  /** The path fields that the library models: `resource`, `sources[].resource` and `superseded_by`. */
  def of(bundle: Bundle, concept: Concept): Chunk[PathField] =
    val fields  = concept.frontmatter
    val sources = fields.sources.map(_.resource).filterNot(isDescriptor)
    val values  =
      fields.resource.toChunk.map(value => ("resource", "resource", value)) ++
        sources.map(value => ("sources.resource", "sources", value)) ++
        fields.supersededBy.toChunk.map(value => ("superseded_by", "superseded_by", value))
    values.map((field, key, value) =>
      PathField(field, value, concept.lineOfKey(key), bundle.resolve(concept.path, value))
    )

  /**
   * A source can be a description such as `all queries in BigQuery project X`, which is not a path (§5.1). A path must
   * have its spaces encoded (§6), so a space means a description, unless the start of the value says otherwise.
   */
  private def isDescriptor(value: String): Boolean =
    value.contains(" ") && !value.startsWith("/") && !OkfPath.hasScheme(value)
