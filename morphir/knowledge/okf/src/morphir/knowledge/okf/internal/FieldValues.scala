package morphir.knowledge.okf.internal

import kyo.*
import kyo.schema.*
import morphir.knowledge.okf.{Concept, FieldKey, Frontmatter, SourceRef, StaleAfter}

/** Reads a frontmatter key by name, whether the library models it or not. */
private[okf] object FieldValues:

  /**
   * Every top-level key with its value.
   *
   * The text between the fences has the values as written, so that `id: 007` is not 7. Only a concept that was not
   * parsed from frontmatter, such as a GitHub issue, gives the values of its typed fields.
   */
  def read(concept: Concept): Map[String, YamlValue] =
    concept.frontmatterText.map(text => YamlValue.parse(text.unwrap)) match
      // The last of two equal keys counts, as it does in `toMap`.
      case Present(Result.Success(YamlValue.Mapping(entries))) => entries.toMap
      case _                                                   => typed(concept.frontmatter)

  private def typed(fields: Frontmatter): Map[String, YamlValue] =
    val texts = Chunk(
      "type"          -> fields.`type`,
      "title"         -> fields.title,
      "description"   -> fields.description,
      "resource"      -> fields.resource,
      "status"        -> fields.status.map(_.raw),
      "superseded_by" -> fields.supersededBy,
      "stale_after"   -> fields.staleAfter.map {
        case StaleAfter.At(instant)    => instant.toString
        case StaleAfter.Malformed(raw) => raw
      },
      "okf_version" -> fields.okfVersion,
      "license"     -> fields.license
    ).flatMap((key, value) => value.toChunk.map(value => (key, text(value))))
    val lists =
      Chunk(
        "tags"    -> YamlValue.Sequence(fields.tags.map(text)),
        "sources" -> YamlValue.Sequence(fields.sources.map(source))
      )
    fields.extensions.map((key, value) => (key, of(value))) ++ lists ++ texts

  private def text(value: String): YamlValue = YamlValue.Scalar(value, Structure.Value.Str(value))

  private def source(source: SourceRef): YamlValue = YamlValue.Mapping(Chunk("resource" -> text(source.resource)))

  private def of(value: Structure.Value): YamlValue =
    value match
      case Structure.Value.Sequence(items)  => YamlValue.Sequence(items.map(of))
      case Structure.Value.Record(fields)   => YamlValue.Mapping(fields.map((key, field) => (key, of(field))))
      case Structure.Value.Str(written)     => text(written)
      case Structure.Value.Bool(written)    => YamlValue.Scalar(written.toString, value)
      case Structure.Value.Integer(written) => YamlValue.Scalar(written.toString, value)
      case Structure.Value.Decimal(written) => YamlValue.Scalar(written.toString, value)
      case Structure.Value.BigNum(written)  => YamlValue.Scalar(written.toString, value)
      case other                            => YamlValue.Scalar(other.toString, other)

  /** The text of the key, or the texts in its list. An empty text is not one of them, and a mapping has none. */
  def texts(concept: Concept, key: FieldKey): Chunk[String] =
    concept.fields.get(key.value) match
      case Some(YamlValue.Sequence(items)) => items.flatMap(text)
      case Some(value)                     => text(value)
      case None                            => Chunk.empty

  private def text(value: YamlValue): Chunk[String] =
    value match
      case YamlValue.Scalar(text, _) if !value.isAbsent => Chunk(text)
      case _                                            => Chunk.empty

  /** Whether the key has a value of any shape that is not empty. */
  def hasValue(concept: Concept, key: FieldKey): Boolean = concept.fields.get(key.value).exists(isFilled)

  private def isFilled(value: YamlValue): Boolean =
    value match
      case YamlValue.Scalar(text, _)  => !value.isAbsent && !text.isBlank
      case YamlValue.Sequence(items)  => items.exists(isFilled)
      case YamlValue.Mapping(entries) => entries.nonEmpty
