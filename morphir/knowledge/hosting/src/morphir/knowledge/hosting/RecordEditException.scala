package morphir.knowledge.hosting

import kyo.*
import morphir.MorphirException
import morphir.knowledge.okf.{DocKey, Finding, IdPrefix, RecordId, StorePath}

/** Why there is no safe plan for a new id. Nothing is written. Usable as an exception at a user-facing boundary. */
enum RecordEditException(message: String) extends MorphirException(message) derives CanEqual:

  /** No register has the document. It does not exist, has another type, or is in a bundle without such records. */
  case NotARecord(key: DocKey)
      extends RecordEditException(s"`${key.show}` is not a decision record or an intent of the knowledge base")

  /** The record is copied from another repository, so it gets its id there. */
  case MirroredRecord(path: StorePath)
      extends RecordEditException(s"`${path.value}` is copied from another repository, so change it there")

  /** The file name of the record does not start with an id. */
  case NoId(path: StorePath)
      extends RecordEditException(s"the file name of `${path.value}` does not start with an id that could change")

  /** The root index of the bundle does not register the prefix. */
  case PrefixNotRegistered(prefix: IdPrefix, index: DocKey, registered: Chunk[(IdPrefix, String)])
      extends RecordEditException(
        s"the prefix `${prefix.value}` is not registered in `record_prefixes` of ${index.show}. " +
          (if registered.isEmpty then "It registers none"
           else s"It registers ${registered.map((known, meaning) => s"`${known.value}` ($meaning)").mkString(", ")}")
      )

  /** These records of the bundle have the id, or had it. A number is never given to a second record. */
  case IdTaken(id: RecordId, by: Chunk[StorePath])
      extends RecordEditException(
        s"the id `${id.show}` is or was the id of ${by.map(path => s"`${path.value}`").mkString(", ")}"
      )

  /** The name is the same on a disk that does not distinguish the letter case. */
  case FileExists(path: StorePath, existing: StorePath)
      extends RecordEditException(s"cannot make `${path.value}`: there is already `${existing.value}`")

  /** After the change, the text would name only the other records. */
  case AmbiguousReference(document: StorePath, line: Maybe[Int], reference: String, records: Chunk[StorePath])
      extends RecordEditException(
        s"${RecordEditException.at(document, line)}: $reference can name " +
          s"${records.map(path => s"`${path.value}`").mkString(" or ")}. Write the path of the one that it means first"
      )

  /** The heading with the id changes, and no check reads the fragment of a link. */
  case LinkToHeading(document: StorePath, line: Maybe[Int], reference: String)
      extends RecordEditException(
        s"${RecordEditException.at(document, line)}: $reference goes to the heading that starts with the old id. " +
          "Remove the fragment first"
      )

  /** The record does not have a frontmatter in which the plan can place the key. */
  case FormerIdsNotPlaced(path: StorePath)
      extends RecordEditException(s"cannot add the key `former_ids` to the frontmatter of `${path.value}`")

  /**
   * These references would name something else. Most are in a form that a plan does not change, such as a link with a
   * definition, or are in a mirrored document.
   */
  case ReferencesChanged(changes: Chunk[ReferenceChange])
      extends RecordEditException(
        s"references would not name the same document any more:${changes.map(change => s"\n  ${change.show}").mkString}"
      )

  /** A rule has more findings of a severity about a file than before. These are all that it would have. */
  case FindingsAdded(findings: Chunk[(Maybe[StorePath], Finding)])
      extends RecordEditException(
        "the checks would report more than before:" + findings.map((path, finding) =>
          s"\n  ${path.fold("")(file => s"${RecordEditException.at(file, finding.line)}: ")}" +
            s"${finding.severity.show} ${finding.rule.value}: ${finding.message}"
        ).mkString
      )

object RecordEditException:

  private def at(path: StorePath, line: Maybe[Int]): String =
    s"${path.value}${line.fold("")(number => s":$number")}"
