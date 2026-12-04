package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.YamlValue

import java.util.Locale

/** A state that a [[Register]] defines, such as `Accepted`. [[Register.stateOf]] finds it for a text. */
opaque type StateName = String

object StateName:

  given CanEqual[StateName, StateName] = CanEqual.derived

  private[okf] def of(text: String): Maybe[StateName] = Maybe(text.trim).filter(_.nonEmpty)

  extension (state: StateName)

    /** The state as the register writes it. */
    def value: String = state

    private[okf] def isWritten(text: String): Boolean = comparable(state) == comparable(text)

  private def comparable(text: String): String =
    text.filterNot(char => char == '-' || char.isWhitespace).toLowerCase(Locale.ROOT)

/**
 * What a root index registers as id prefixes.
 *
 * @param meanings
 *   each prefix with the text that says what it is for
 * @param malformed
 *   the keys of the entries that are not a prefix with a text. A value that is not a mapping is one such entry, as
 *   written.
 */
final case class RegisteredPrefixes(
    meanings: Chunk[(IdPrefix, String)] = Chunk.empty,
    malformed: Chunk[String] = Chunk.empty
) derives CanEqual:

  def contains(prefix: IdPrefix): Boolean = meanings.exists((registered, _) => registered == prefix)

/**
 * What a record can be called, for a search that takes a record of any type.
 *
 * @param fileName
 *   the name of its file, with or without `.md`
 * @param formerIds
 *   the ids that it had before, as written. A text that is not an id has no effect.
 */
final case class RecordNames(fileName: String, formerIds: Chunk[String] = Chunk.empty) derives CanEqual

/** The records that a text names, and how. Except for [[NotFound]], there is at least one. */
enum FoundRecords[+A] derives CanEqual:

  /** They have the id now. */
  case ById(id: RecordId, records: Chunk[A])

  /** They have the file name. Only records in different directories can share one. */
  case ByName(records: Chunk[A])

  /** They had the id, and no record has it now. */
  case ByFormerId(id: RecordId, records: Chunk[A])

  case NotFound

/**
 * The concepts of one type as records with an id and a state, such as decision records.
 *
 * A register is data. It says what the records are and how they refer to each other, and it reports nothing. A
 * [[Profile]] can make findings from it. [[in]] gives the records of one bundle.
 *
 * mission-control has the same type. This one has only the side that reads: no transitions, no templates, and no ids
 * from a frontmatter key. Its record ids can have a prefix, and `superseded_by` can also be a path, as OKF v0.3 §5.4
 * says.
 *
 * @param name
 *   the name for messages, such as `decisions`
 * @param conceptType
 *   the `type` of the concepts that are records. Letter case does not count.
 * @param idWidth
 *   how many digits the number of an id has at least
 * @param stateKey
 *   the key with the state of a record
 * @param supersededStates
 *   the states in which a record must name a successor
 * @param supersedesKey
 *   the key in which a record lists the records that it replaces
 * @param bundleFlag
 *   the key of a root index that must be `true` in a bundle that has records. Every bundle can have them when it is
 *   absent.
 * @param prefixesKey
 *   the key of a root index that registers the prefixes of ids. Every prefix is accepted when it is absent.
 * @param formerIdsKey
 *   the key in which a record lists the ids that it had before
 */
final case class Register private (
    name: String,
    conceptType: String,
    idWidth: Int,
    stateKey: FieldKey,
    states: Chunk[StateName],
    supersededStates: Chunk[StateName],
    supersedesKey: Maybe[FieldKey],
    bundleFlag: Maybe[FieldKey],
    prefixesKey: Maybe[FieldKey],
    formerIdsKey: Maybe[FieldKey]
) derives CanEqual:

  /** The state that a text means. Letter case, hyphens and spaces do not count, so `in-progress` is `InProgress`. */
  def stateOf(text: String): Maybe[StateName] = Maybe.fromOption(states.find(_.isWritten(text)))

  /** Whether a bundle can have records of this register. */
  def appliesTo(bundle: Placed): Boolean =
    bundleFlag.forall(flag =>
      bundle.bundle.index.exists(_.texts(flag).headMaybe.exists(_.trim.equalsIgnoreCase("true")))
    )

  /**
   * The records of one bundle.
   *
   * @param includes
   *   whether a concept of the type is a record. It can leave out documents that are copied from another repository.
   */
  def in(bundle: Placed, includes: Concept => Boolean = _ => true): BundleRecords =
    BundleRecords(this, bundle, includes)

  /** The id that a person writes, in any letter case and without the zeros in front, such as `ui-2` for `UI-0002`. */
  def readId(text: String): Maybe[RecordId] =
    // Only ASCII letters, because others can become one, such as the Turkish `ı`.
    RecordId.ofText(text.trim.map(char => if char >= 'a' && char <= 'z' then char.toUpper else char), idWidth)

  /** The id at the start of a file name. Its prefix has upper-case letters only. */
  def idOfFile(name: String): Maybe[RecordId] = RecordId.ofFileName(name, idWidth)

  /**
   * The records that a text names: those that have it as id now, or else as file name without `.md`, or else those that
   * had it as id.
   *
   * @param records
   *   where to search, in the order of the answer. They can be of several bundles.
   */
  def find[A](text: String, records: Chunk[A])(names: A => RecordNames): FoundRecords[A] =
    val id      = readId(text)
    val current = records.filter(record => id.exists(asked => idOfFile(names(record).fileName).contains(asked)))
    val named   = records.filter(record => names(record).fileName.stripSuffix(".md") == text.trim)
    val former  = records.filter(record => id.exists(formerIds(names(record)).contains))
    id match
      case Present(asked) if current.nonEmpty => FoundRecords.ById(asked, current)
      case _ if named.nonEmpty                => FoundRecords.ByName(named)
      case Present(asked) if former.nonEmpty  => FoundRecords.ByFormerId(asked, former)
      case _                                  => FoundRecords.NotFound

  /**
   * The id after the highest one with the prefix, or without a prefix. A former id counts, so no id is given to a
   * second record.
   */
  def nextId(prefix: Maybe[IdPrefix], records: Chunk[RecordNames]): RecordId =
    val taken = records.flatMap(names => idOfFile(names.fileName).toChunk ++ formerIds(names))
    RecordId.after(prefix, Maybe.fromOption(taken.filter(_.prefix == prefix).maxOption), idWidth)

  private[okf] def formerIds(names: RecordNames): Chunk[RecordId] =
    names.formerIds.flatMap(written => RecordId.ofText(written.trim, idWidth).toChunk)

  private[okf] def prefixes(bundle: Placed): RegisteredPrefixes =
    val written =
      for
        key   <- prefixesKey
        index <- bundle.bundle.index
        value <- Maybe.fromOption(index.fields.get(key.value))
        if !value.isAbsent
      yield value
    written match
      case Absent                              => RegisteredPrefixes()
      case Present(YamlValue.Mapping(entries)) =>
        val read = entries.map((key, value) => (key, IdPrefix.parse(key).value, Register.meaning(value)))
        RegisteredPrefixes(
          meanings = read.collect { case (_, Present(prefix), Present(meaning)) => (prefix, meaning) },
          malformed = read.collect { case (key, prefix, meaning) if prefix.isEmpty || meaning.isEmpty => key }
        )
      case Present(other) => RegisteredPrefixes(malformed = Chunk(other.show))

object Register:

  /**
   * Makes a register from texts.
   *
   * It fails when a key is not a [[FieldKey]], when a state is blank, when a superseded state is not one of the states,
   * and when the width of the ids is not from 1 to 9.
   */
  def of(
      name: String,
      conceptType: String,
      states: Chunk[String],
      supersededStates: Chunk[String] = Chunk.empty,
      stateKey: String = "state",
      supersedesKey: Maybe[String] = Absent,
      bundleFlag: Maybe[String] = Absent,
      prefixesKey: Maybe[String] = Absent,
      idWidth: Int = 4,
      formerIdsKey: Maybe[String] = Absent
  ): Result[OkfError, Register] =
    def invalid(problem: String): Result[OkfError, Nothing] = Result.fail(OkfError.InvalidRegister(name, problem))

    def key(text: Maybe[String]): Result[OkfError, Maybe[FieldKey]] =
      text match
        case Present(written) => FieldKey.parse(written).map(Present(_))
        case Absent           => Result.succeed(Absent)

    val known   = states.flatMap(StateName.of(_).toChunk)
    val unknown = supersededStates.filterNot(state => known.exists(_.isWritten(state)))
    if known.length != states.length then invalid("a state is blank")
    else if unknown.nonEmpty then
      invalid(s"the superseded state `${unknown.mkString("`, `")}` is not one of its states")
    else if idWidth < 1 || idWidth > 9 then invalid(s"the width of an id is from 1 to 9, and $idWidth is not")
    else
      for
        state      <- FieldKey.parse(stateKey)
        supersedes <- key(supersedesKey)
        flag       <- key(bundleFlag)
        prefixes   <- key(prefixesKey)
        formerIds  <- key(formerIdsKey)
      yield Register(
        name = name,
        conceptType = conceptType,
        idWidth = idWidth,
        stateKey = state,
        states = known,
        supersededStates = known.filter(state => supersededStates.exists(state.isWritten)),
        supersedesKey = supersedes,
        bundleFlag = flag,
        prefixesKey = prefixes,
        formerIdsKey = formerIds
      )

  private def meaning(value: YamlValue): Maybe[String] =
    value match
      case YamlValue.Scalar(text, _) if !value.isAbsent && !text.isBlank => Present(text.trim)
      case _                                                             => Absent
