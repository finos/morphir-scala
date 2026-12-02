package morphir.knowledge.okf.internal

import kyo.*
import kyo.schema.*
import morphir.knowledge.okf.{Frontmatter, OkfError, OkfWarning, SourceRef, StaleAfter, Status}

/** The modelled keys after normalizing: each scalar is a string, and each list is a list. */
private[okf] final case class FrontmatterFields(
    `type`: Maybe[String] = Absent,
    title: Maybe[String] = Absent,
    description: Maybe[String] = Absent,
    resource: Maybe[String] = Absent,
    status: Maybe[String] = Absent,
    @rename("superseded_by") supersededBy: Maybe[String] = Absent,
    @rename("stale_after") staleAfter: Maybe[String] = Absent,
    @rename("okf_version") okfVersion: Maybe[String] = Absent,
    license: Maybe[String] = Absent,
    tags: Chunk[String] = Chunk.empty,
    sources: Chunk[SourceRef] = Chunk.empty
) derives CanEqual, Schema

/**
 * Reads frontmatter in two stages: YAML text to a [[YamlValue]], then a normalized record to [[FrontmatterFields]].
 *
 * Normalizing applies OKF v0.3 §11.2, which no typed decode can do by itself: `tags: sales` is a string where the type
 * wants a list, and `description:` is a null where the type wants a string.
 */
private[okf] object FrontmatterReader:

  def read(raw: String): Result[OkfError, Frontmatter.Decoded] =
    YamlValue.parse(raw) match
      case Result.Success(YamlValue.Mapping(entries))                => decode(lastOfEachKey(entries))
      case Result.Success(YamlValue.Scalar(_, Structure.Value.Null)) =>
        Result.succeed(Frontmatter.Decoded(Frontmatter.empty))
      case Result.Success(_)       => invalid("frontmatter is not a YAML mapping", Present(1))
      case Result.Failure(problem) => invalid(problem.message, problem.line)
      case Result.Panic(error)     => Result.Panic(error)

  private def invalid(message: String, line: Maybe[Int] = Absent): Result[OkfError, Nothing] =
    Result.fail(OkfError.InvalidFrontmatter(message, line = line))

  /** Producers must not write duplicate keys (§4). When one does, the last value counts. */
  private def lastOfEachKey(entries: Chunk[(String, YamlValue)]): Chunk[(String, YamlValue)] =
    Chunk.from(entries.reverse.distinctBy((key, _) => key).reverse)

  private def decode(entries: Chunk[(String, YamlValue)]): Result[OkfError, Frontmatter.Decoded] =
    val present             = entries.filterNot((_, value) => value.isAbsent)
    val (modelled, unknown) = present.partition((key, _) => isModelled(key))
    val fields              = modelled.map((key, value) => (key, field(key, value)))
    val record              = fields.flatMap((key, read) => read.value.toChunk.map(value => (key, value)))
    Structure.decode[FrontmatterFields](Structure.Value.Record(record)) match
      case Result.Success(typed) =>
        Result.succeed(
          Frontmatter.Decoded(
            frontmatter = frontmatter(typed, unknown.map(extension).toMap),
            warnings = fields.flatMap((_, read) => read.warnings)
          )
        )
      case Result.Failure(error) => invalid(error.toString)
      case Result.Panic(error)   => Result.Panic(error)

  private def frontmatter(fields: FrontmatterFields, extensions: Map[String, Structure.Value]): Frontmatter =
    Frontmatter(
      `type` = fields.`type`,
      title = fields.title,
      description = fields.description,
      resource = fields.resource,
      status = fields.status.map(Status.parse),
      supersededBy = fields.supersededBy,
      staleAfter = fields.staleAfter.map(StaleAfter.parse),
      okfVersion = fields.okfVersion,
      license = fields.license,
      tags = fields.tags,
      sources = fields.sources,
      extensions = extensions
    )

  private type Read = (value: Maybe[Structure.Value], warnings: Chunk[OkfWarning])

  private val TextKeys: Set[String] =
    Set("type", "title", "description", "resource", "status", "superseded_by", "stale_after", "okf_version", "license")

  private def isModelled(key: String): Boolean = TextKeys.contains(key) || key == "tags" || key == "sources"

  private def field(key: String, value: YamlValue): Read =
    key match
      case "tags"    => list(value)((item, index) => text(s"tags[$index]", item))
      case "sources" => list(value)(source)
      case _         => text(key, value)

  /** The keys for which an absent value means "current" or "fresh", so that another shape must not read as absent. */
  private val KeptKeys: Set[String] = Set("status", "stale_after")

  private def text(key: String, value: YamlValue): Read =
    value match
      case YamlValue.Scalar(written, _) => (value = Present(Structure.Value.Str(written)), warnings = Chunk.empty)
      case other                        =>
        val kept = if KeptKeys.contains(key) then Present(Structure.Value.Str(other.show)) else Absent
        (value = kept, warnings = Chunk(OkfWarning.UnexpectedShape(key)))

  /** One item is a list with one item (§11.2). An item that is itself absent is skipped. */
  private def items(value: YamlValue): Chunk[YamlValue] =
    value match
      case YamlValue.Sequence(items) => items
      case item                      => Chunk(item)

  private def list(value: YamlValue)(item: (YamlValue, Int) => Read): Read =
    val read =
      items(value).zipWithIndex.filterNot((entry, _) => entry.isAbsent).map((entry, index) => item(entry, index))
    (
      value = Present(Structure.Value.Sequence(read.flatMap(_.value.toChunk))),
      warnings = read.flatMap(_.warnings)
    )

  private def source(entry: YamlValue, index: Int): Read =
    val fields = entry match
      case YamlValue.Mapping(entries) =>
        lastOfEachKey(entries)
          .filter((key, value) => SourceKeys.contains(key) && !value.isAbsent)
          .map((key, value) => (key, text(s"sources[$index].$key", value)))
      case _ => Chunk.empty
    val record   = fields.flatMap((key, read) => read.value.toChunk.map(value => (key, value)))
    val warnings = fields.flatMap((_, read) => read.warnings)
    if record.exists((key, _) => key == "resource") then
      (value = Present(Structure.Value.Record(record)), warnings = warnings)
    else (value = Absent, warnings = Chunk(OkfWarning.SourceWithoutResource(index)))

  private val SourceKeys: Set[String] = Set("id", "resource", "title")

  private val ListExtensions: Set[String] = Set("verified", "parameters")

  /** The library models neither `verified` nor `parameters`, but both are lists by definition. */
  private def extension(key: String, value: YamlValue): (String, Structure.Value) =
    if ListExtensions.contains(key) then (key, Structure.Value.Sequence(items(value).map(_.toStructure)))
    else (key, value.toStructure)
