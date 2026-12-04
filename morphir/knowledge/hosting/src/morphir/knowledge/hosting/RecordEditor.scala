package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.hosting.internal.NewIdPlanner
import morphir.knowledge.okf.*

/** The id that a record gets. */
enum NewId derives CanEqual:

  /** The next free one of a prefix, or without a prefix. */
  case Next(prefix: Maybe[IdPrefix])

  /** This one. [[Register.readId]] gives it for a text. */
  case Exactly(id: RecordId)

/**
 * A request for a new id of one record.
 *
 * @param record
 *   a decision record or an intent, as [[RecordProfile]] has them
 * @param mirrors
 *   the trees that are copied from another repository. A plan does not change a document in them.
 * @param checks
 *   the checks that must not report more after the change. Each of them runs on the knowledge base as it is and as it
 *   would be, at one instant, and without a [[SourceHistory]].
 */
final case class NewIdRequest(
    record: DocKey,
    id: NewId,
    mirrors: MirrorPolicy = MirrorPolicy.none,
    checks: Chunk[CheckPlan] = Chunk.empty
)

/**
 * Lines of a file that a plan changes, without their line endings.
 *
 * @param file
 *   the file after the change
 * @param line
 *   the first line after the change, counted from 1
 * @param before
 *   the old lines. There are none when the plan adds a line.
 */
final case class LineChange(file: StorePath, line: Int, before: Chunk[String], after: Chunk[String]) derives CanEqual

/** Why a line is a [[Mention]]. */
enum MentionKind derives CanEqual:

  /** The line has the old file name, with or without `.md`, for example in a code sample. */
  case FileName

  /** The line has the old id as a word. It can mean another record that has the id now. */
  case Id

/** A line that a plan does not change, and that a person should read. The file and the line are as after the change. */
final case class Mention(file: StorePath, line: Int, text: String, kind: MentionKind) derives CanEqual

/**
 * A new id for a record, with every edit that it needs. A [[KnowledgeStore]] can commit the edits.
 *
 * @param changes
 *   what the edits do, by file and line
 */
final case class NewIdPlan private[hosting] (
    request: NewIdRequest,
    oldId: RecordId,
    newId: RecordId,
    oldFile: StorePath,
    newFile: StorePath,
    edits: StoreEdits,
    changes: Chunk[LineChange],
    mentions: Chunk[Mention]
)

/** Plans changes of records. A plan writes nothing, so a host needs only a [[KnowledgeReader]] for it. */
trait RecordEditor:

  /**
   * Plans a new id for one record: its file name, its first heading when that starts with the old id, the old id in
   * `former_ids`, and every reference to it in the authored documents.
   *
   * It gives a plan only when each reference of the knowledge base names the same document afterwards, and no check of
   * the request reports more than before.
   */
  def planNewId(request: NewIdRequest): NewIdPlan < (Abort[HostingException | RecordEditException] & Async)

  /**
   * Compares the knowledge base as it is now with the one that the plan was made from, as [[planNewId]] does. A host
   * calls it after the commit.
   */
  def verify(plan: NewIdPlan): Unit < (Abort[HostingException | RecordEditException] & Async)

object RecordEditor:

  def live: RecordEditor < Env[KnowledgeReader] = Env.use[KnowledgeReader](NewIdPlanner(_))

  def layer: Layer[RecordEditor, Env[KnowledgeReader]] = Layer(live)
