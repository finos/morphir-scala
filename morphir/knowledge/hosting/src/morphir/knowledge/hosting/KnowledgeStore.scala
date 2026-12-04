package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.hosting.internal.{DiskStore, EditedSnapshot, MemoryStore, StoreFiles}
import morphir.knowledge.okf.{OtherPaths, StorePath}

/**
 * New texts for Markdown files of the knowledge directory, and Markdown files to delete. They write nothing.
 *
 * @param base
 *   the snapshot that the edits were made from. A commit fails when the knowledge directory is not the same any more.
 */
final class StoreEdits private (
    val base: StoreSnapshot,
    val writes: Map[StorePath, String],
    val deletes: Set[StorePath]
):

  /** The base with the edits over it, as the next snapshot would be after a commit. */
  def applied: StoreSnapshot = EditedSnapshot(base, writes, deletes)

object StoreEdits:

  /**
   * Fails for a file that is not a Markdown file, is outside the knowledge directory, or is below a name that starts
   * with `.`, for a file that is written and deleted, and for a deletion of a file that is not there.
   */
  def of(
      base: StoreSnapshot,
      writes: Map[StorePath, String],
      deletes: Set[StorePath] = Set.empty
  ): Result[HostingException, StoreEdits] =
    def problem(path: StorePath): Maybe[String] =
      if !StoreFiles.isVisible(base.directory, path) then
        Present(s"it is not a visible file of `${base.directory.value}`")
      else if !StoreFiles.isMarkdown(path) then Present("it is not a Markdown file")
      else if deletes.contains(path) && writes.contains(path) then Present("it is written and deleted")
      else if deletes.contains(path) && !base.texts.contains(path) then Present("there is no such file to delete")
      else Absent

    Chunk.from(writes.keySet ++ deletes).sorted.flatMap(path => problem(path).toChunk.map((path, _))).headMaybe match
      case Present((path, reason)) => Result.fail(HostingException.EditRefused(path, reason))
      case Absent                  =>
        Result.succeed(new StoreEdits(
          base,
          writes.filterNot((path, text) => base.texts.get(path).contains(text)),
          deletes
        ))

/**
 * A [[KnowledgeReader]] that can also write. Only the operation that writes needs one. A check, and a plan of edits,
 * need the reader.
 */
trait KnowledgeStore extends KnowledgeReader:

  /**
   * Writes the edits, when all texts and file names of the knowledge directory are as in their base. Otherwise it fails
   * with [[HostingException.EditsOutOfDate]] and writes nothing.
   */
  def commit(edits: StoreEdits): Unit < (Abort[HostingException] & Async)

object KnowledgeStore:

  /** A store over texts in memory. Its arguments are those of [[KnowledgeReader.memory]]. A commit is one step. */
  def memory(
      directory: StorePath,
      texts: Map[StorePath, String],
      others: OtherPaths = OtherPaths.empty
  ): KnowledgeStore < Sync = AtomicRef.init(texts).map(MemoryStore(directory, _, others))

  def memoryLayer(
      directory: StorePath,
      texts: Map[StorePath, String],
      others: OtherPaths = OtherPaths.empty
  ): Layer[KnowledgeStore, Sync] = Layer(memory(directory, texts, others))

  /**
   * A store over a directory on disk, which it reads as [[KnowledgeReader.disk]] does. On Scala.js it needs Node.
   *
   * A commit writes the new files, then the changed ones, and then deletes. It replaces each file in one step, so no
   * file is ever half written. A disk has no such step for several files. When one fails, the error lists those that
   * are already changed, and `edits.base` still has their old texts.
   *
   * It does not lock the directory. A program that changes a file in the milliseconds between the comparison and the
   * write is not seen.
   */
  def disk(store: Path, directory: StorePath): KnowledgeStore = DiskStore(store, directory)

  def diskLayer(store: Path, directory: StorePath): Layer[KnowledgeStore, Any] = Layer(disk(store, directory))
