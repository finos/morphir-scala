/**
 * How the commands find a decision record or an intent by what a person writes.
 *
 * The registers of the library read every id. The commands have their own types for a bundle and a document, so this
 * gives the register the names of a [[Doc]], and turns what it found into an answer or an error.
 */

import kyo.*
import morphir.knowledge.hosting.{HostingException, RecordProfile}
import morphir.knowledge.okf.{BundleLabel, DocKey, FoundRecords, IdPrefix, RecordId, RecordNames, Register}

object KbRecords:

  /** The id at the start of the file name. */
  def id(register: Register, doc: Doc): Maybe[RecordId] = register.idOfFile(doc.name)

  def names(register: Register, doc: Doc): RecordNames =
    RecordNames(doc.name, register.formerIdsKey.toChunk.flatMap(key => Chunk.from(doc.fm.strList(key.value))))

  /** The address of a document in the library. */
  def key(bundle: String, path: String): DocKey < Abort[Throwable] =
    Abort.get(BundleLabel.parse(bundle).mapFailure(HostingException.InvalidKnowledge(_))).map(DocKey(_, path))

  /** The id that an entry of `supersedes` means: an id, or a file name that starts with one. */
  def idIn(register: Register, written: String): Maybe[RecordId] =
    register.readId(written).orElse(register.idOfFile(written.trim))

  /** The prefix that a person writes, in any letter case. Both registers have the same form of an id. */
  def prefix(written: String): Result[String, IdPrefix] =
    RecordProfile.intents.readId(s"${written.trim}-1").flatMap(_.prefix)
      .toResult(Result.fail(s"`$written` is not a prefix. A prefix is a letter and then letters or digits, as in `UI`"))

  /** How wide a list makes the ids: 6 characters, or more for a longer one. */
  def idColumn(ids: Seq[String]): Int = ids.map(_.length).foldLeft(6)(_ max _)

  /**
   * How a command writes about the records that it found.
   *
   * @param none
   *   the error when there is none
   * @param several
   *   what they are and what to write in place of the text, such as `intents. Give a file name`
   */
  final case class Wording[R](none: String, several: String, id: R => String, line: R => String)

  /** The record for a command that shows it. A former id is followed, and the note says so. */
  def toShow[R](text: String, found: FoundRecords[R], wording: Wording[R]): Result[String, (R, Maybe[String])] =
    found match
      case FoundRecords.ByFormerId(old, records) =>
        one(old.show, "was the id of", records, wording).map(record =>
          (record, Present(s"`${old.show}` is now `${wording.id(record)}`"))
        )
      case other => current(text, other, wording).map(record => (record, Absent))

  /**
   * The record for a command that changes something. A former id is an error, because the author can mean another
   * record.
   */
  def toChange[R](text: String, found: FoundRecords[R], wording: Wording[R]): Result[String, R] =
    found match
      case FoundRecords.ByFormerId(old, records) =>
        Result.fail(
          s"`${old.show}` is now ${records.map(record => s"`${wording.id(record)}`").mkString(" or ")}. " +
            "Give the id that the record has now"
        )
      case other => current(text, other, wording)

  private def current[R](text: String, found: FoundRecords[R], wording: Wording[R]): Result[String, R] =
    found match
      case FoundRecords.ById(_, records) => one(text, "names", records, wording)
      case FoundRecords.ByName(records)  => one(text, "names", records, wording)
      case _                             => Result.fail(wording.none)

  private def one[R](text: String, verb: String, records: Chunk[R], wording: Wording[R]): Result[String, R] =
    if records.length == 1 then Result.succeed(records(0))
    else
      Result.fail(
        s"`$text` $verb ${records.length} ${wording.several}:" +
          records.map(record => s"\n  ${wording.line(record)}").mkString
      )
