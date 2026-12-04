package morphir.knowledge.okf

import kyo.*

/**
 * A concept as a record of a [[Register]].
 *
 * @param id
 *   the id at the start of the file name. The rest of the name is for the reader, and is not a part of it.
 * @param state
 *   the state as written. [[Register.stateOf]] says which of its states it is.
 */
final case class RegisterRecord(key: DocKey, id: Maybe[RecordId], state: Maybe[String], document: Concept)
    derives CanEqual:

  /** The file name without `.md`, such as `0002-use-yaml`. */
  def name: String = key.path.split('/').last.stripSuffix(".md")

  /** The id, or the file name when there is none. */
  def show: String = id.map(_.show).getOrElse(name)

/** How a record is written in another one. */
enum ReferenceForm derives CanEqual:

  /** A path, which resolves as an OKF path field (v0.3 §6). */
  case ByPath

  /** A complete record id. */
  case ById

  /** A file name without `.md`. */
  case ByName

/** What a [[RecordReference]] names in the register and the bundle of the record that has it. */
enum ReferenceTarget derives CanEqual:
  case Unresolved
  case One(record: RegisterRecord)

  /** Several records share the id or the file name. A path never gives this. */
  case Ambiguous(all: Chunk[RegisterRecord])

  /** Every record that the reference can mean. */
  def records: Chunk[RegisterRecord] =
    this match
      case Unresolved     => Chunk.empty
      case One(record)    => Chunk(record)
      case Ambiguous(all) => all

object ReferenceTarget:

  private[okf] def of(found: Chunk[RegisterRecord]): ReferenceTarget =
    found.toList match
      case Nil        => Unresolved
      case one :: Nil => One(one)
      case _          => Ambiguous(found)

/** A record that another one names: the text, its form, and what it means. */
final case class RecordReference(written: String, form: ReferenceForm, target: ReferenceTarget) derives CanEqual:

  /** Whether the record is the one, or one of those, that the reference can mean. */
  def names(record: RegisterRecord): Boolean = target.records.exists(_.key == record.key)

/** Something that does not agree between the records of one bundle. Each problem is about its first record. */
enum SupersessionIssue derives CanEqual:

  /** A record is in a superseded state and has no `superseded_by`. */
  case MissingSuccessor(record: RegisterRecord)

  /** The `superseded_by` of a record names no record. */
  case UnknownSuccessor(record: RegisterRecord, reference: RecordReference)

  /** An entry of the `supersedes` key names no record. */
  case UnknownPredecessor(record: RegisterRecord, reference: RecordReference)

  /** `from` names `to`, and `to` does not name `from` in the key `missing`. */
  case OneWay(from: RegisterRecord, to: RegisterRecord, missing: FieldKey)

/**
 * The records of one [[Register]] in one bundle. [[Register.in]] makes it. Every answer is about these records only.
 */
final class BundleRecords private[okf] (val register: Register, val bundle: Placed, includes: Concept => Boolean):

  /** In path order. There are none when the register does not apply to the bundle. */
  val records: Chunk[RegisterRecord] =
    if !register.appliesTo(bundle) then Chunk.empty
    else
      val concepts = bundle.bundle.concepts.filter(concept =>
        concept.frontmatter.`type`.exists(_.trim.equalsIgnoreCase(register.conceptType)) && includes(concept)
      )
      Chunk.from(concepts.sortBy(_.path)).map { concept =>
        val key = bundle.key(concept)
        RegisterRecord(
          key,
          RecordId.ofFileName(key.path.split('/').last, register.idWidth),
          concept.texts(register.stateKey).headMaybe,
          concept
        )
      }

  private val byId: Map[RecordId, Chunk[RegisterRecord]] =
    records.flatMap(record => record.id.toChunk.map(id => (id, record))).groupMap((id, _) => id)((_, record) => record)

  private val byName: Map[String, Chunk[RegisterRecord]] = records.groupBy(_.name)

  private val byPath: Map[String, RegisterRecord] = records.map(record => (record.key.path, record)).toMap

  /** Each id that more than one record has, with those records, in the order of the ids. */
  def duplicates: Chunk[(RecordId, Chunk[RegisterRecord])] =
    Chunk.from(byId.toSeq.filter((_, sharing) => sharing.length > 1).sortBy((id, _) => id))

  /** The prefixes that the root index of the bundle registers. */
  val prefixes: RegisteredPrefixes = register.prefixes(bundle)

  /** The records whose prefix is not registered in the bundle. A register without a key for prefixes has none. */
  def unregistered: Chunk[RegisterRecord] =
    if register.prefixesKey.isEmpty then Chunk.empty
    else records.filter(_.id.flatMap(_.prefix).exists(prefix => !prefixes.contains(prefix)))

  /** The ids that a record had before, in the order as written. A text that is not an id is left out. */
  def formerIds(record: RegisterRecord): Chunk[RecordId] = register.formerIds(names(record))

  /** The records that a text names. See [[Register.find]]. */
  def find(text: String): FoundRecords[RegisterRecord] = register.find(text, records)(names)

  /** The next free id of the bundle. See [[Register.nextId]]. */
  def nextId(prefix: Maybe[IdPrefix]): RecordId = register.nextId(prefix, records.map(names))

  private def names(record: RegisterRecord): RecordNames =
    RecordNames(record.name, register.formerIdsKey.toChunk.flatMap(record.document.texts))

  /** The state of a record, when the register knows it. */
  def stateOf(record: RegisterRecord): Maybe[StateName] = record.state.flatMap(register.stateOf)

  /** What the `superseded_by` of a record names. A complete record id is an id, and any other text is a path. */
  def successor(record: RegisterRecord): Maybe[RecordReference] =
    record.document.frontmatter.supersededBy.map(_.trim).filter(_.nonEmpty).map { written =>
      RecordId.ofText(written, register.idWidth) match
        case Present(id) => reference(written, ReferenceForm.ById, byId.getOrElse(id, Chunk.empty))
        case Absent      => reference(written, ReferenceForm.ByPath, atPath(record, written).toChunk)
    }

  /** What the entries of the `supersedes` key of a record name, by id or by file name. */
  def predecessors(record: RegisterRecord): Chunk[RecordReference] =
    register.supersedesKey.toChunk.flatMap(record.document.texts).map(_.trim).filter(_.nonEmpty).map { written =>
      RecordId.ofText(written, register.idWidth) match
        case Present(id) => reference(written, ReferenceForm.ById, byId.getOrElse(id, Chunk.empty))
        case Absent      => reference(written, ReferenceForm.ByName, byName.getOrElse(written, Chunk.empty))
    }

  /**
   * The problems of every record. A pair is checked only when the register has a `supersedes` key, and it agrees when
   * each record is one of those that the other one names.
   */
  def supersessionIssues: Chunk[SupersessionIssue] =
    records.flatMap { record =>
      val next     = successor(record)
      val previous = predecessors(record)
      val missing  =
        if next.isEmpty && stateOf(record).exists(register.supersededStates.contains) then
          Chunk(SupersessionIssue.MissingSuccessor(record))
        else Chunk.empty
      missing ++
        next.toChunk.filter(isUnresolved).map(SupersessionIssue.UnknownSuccessor(record, _)) ++
        next.toChunk.flatMap(oneWayTo(record, _)) ++
        previous.filter(isUnresolved).map(SupersessionIssue.UnknownPredecessor(record, _)) ++
        previous.flatMap(oneWayFrom(record, _))
    }

  private def oneWayTo(record: RegisterRecord, next: RecordReference): Chunk[SupersessionIssue] =
    register.supersedesKey.toChunk.flatMap(key =>
      next.target.records
        .filterNot(other => predecessors(other).exists(_.names(record)))
        .map(other => SupersessionIssue.OneWay(record, other, key))
    )

  private def oneWayFrom(record: RegisterRecord, previous: RecordReference): Chunk[SupersessionIssue] =
    previous.target.records
      .filterNot(other => successor(other).exists(_.names(record)))
      .map(other => SupersessionIssue.OneWay(record, other, FieldKey.supersededBy))

  private def isUnresolved(reference: RecordReference): Boolean = reference.target == ReferenceTarget.Unresolved

  private def reference(written: String, form: ReferenceForm, found: Chunk[RegisterRecord]): RecordReference =
    RecordReference(written, form, ReferenceTarget.of(found))

  private def atPath(record: RegisterRecord, written: String): Maybe[RegisterRecord] =
    bundle.bundle.resolve(record.document.path, written) match
      case PathResolution.InBundle(path)                          => Maybe.fromOption(byPath.get(path))
      case PathResolution.RootFallback(path)                      => Maybe.fromOption(byPath.get(path))
      case PathResolution.Escapes(_) | PathResolution.External(_) => Absent
