package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, StoreEdits, StoreSnapshot}
import morphir.knowledge.okf.{OtherPaths, StorePath}

/** A snapshot with edits over it. It asks the old one about every path that the edits do not change. */
private[hosting] final class EditedSnapshot(
    base: StoreSnapshot,
    writes: Map[StorePath, String],
    deletes: Set[StorePath]
) extends StoreSnapshot:

  val directory: StorePath = base.directory

  val texts: Map[StorePath, String] = base.texts -- deletes ++ writes

  val assets: Set[StorePath] = base.assets

  def existing(paths: Set[StorePath]): OtherPaths < (Abort[HostingException] & Async) =
    base.existing(paths).map(others =>
      OtherPaths(
        files = others.files -- deletes ++ writes.keySet.intersect(paths),
        directories = others.directories ++ writes.keySet.flatMap(StoreFiles.parents).intersect(paths)
      )
    )

private[hosting] object EditedSnapshot:

  /** Fails with every file that is different from the base of the edits, new or gone. */
  def requireBase(edits: StoreEdits, now: StoreSnapshot): Result[HostingException, Unit] =
    val base    = edits.base
    val texts   = (base.texts.keySet ++ now.texts.keySet).filter(path => base.texts.get(path) != now.texts.get(path))
    val assets  = (base.assets -- now.assets) ++ (now.assets -- base.assets)
    val changed = Chunk.from(texts ++ assets).distinct.sorted
    if base.directory != now.directory then
      Result.fail(HostingException.EditRefused(base.directory, s"the store has the directory `${now.directory.value}`"))
    else if changed.nonEmpty then Result.fail(HostingException.EditsOutOfDate(changed))
    else Result.unit
