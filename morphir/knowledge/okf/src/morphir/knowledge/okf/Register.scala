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
    prefixesKey: Maybe[FieldKey]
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
      idWidth: Int = 4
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
      yield Register(
        name = name,
        conceptType = conceptType,
        idWidth = idWidth,
        stateKey = state,
        states = known,
        supersededStates = known.filter(state => supersededStates.exists(state.isWritten)),
        supersedesKey = supersedes,
        bundleFlag = flag,
        prefixesKey = prefixes
      )

  private def meaning(value: YamlValue): Maybe[String] =
    value match
      case YamlValue.Scalar(text, _) if !value.isAbsent && !text.isBlank => Present(text.trim)
      case _                                                             => Absent
