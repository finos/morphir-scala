package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, KnowledgeStore, StoreEdits, StoreSnapshot}
import morphir.knowledge.okf.{OtherPaths, StorePath}

private[hosting] final class MemoryStore(
    directory: StorePath,
    files: AtomicRef[Map[StorePath, String]],
    others: OtherPaths
) extends KnowledgeStore:

  def snapshot: StoreSnapshot < (Abort[HostingException] & Async) = files.get.map(snapshotOf)

  def commit(edits: StoreEdits): Unit < (Abort[HostingException] & Async) =
    files.get.map { before =>
      for
        now <- snapshotOf(before)
        _   <- Abort.get(EditedSnapshot.requireBase(edits, now))
        taken = Chunk.from(edits.writes.keySet).filter(others.files.contains).sorted
        _       <- Abort.when(taken.nonEmpty)(HostingException.EditsOutOfDate(taken))
        written <- files.compareAndSet(before, before -- edits.deletes ++ edits.writes)
        _       <- if written then Kyo.unit else commit(edits)
      yield ()
    }

  private def snapshotOf(texts: Map[StorePath, String]): StoreSnapshot < (Abort[HostingException] & Async) =
    MemoryReader(directory, texts, others).snapshot
