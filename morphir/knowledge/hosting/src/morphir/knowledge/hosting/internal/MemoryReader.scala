package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, KnowledgeReader, StoreSnapshot}
import morphir.knowledge.okf.{OtherPaths, StorePath}

private[hosting] final class MemoryReader(at: StorePath, files: Map[StorePath, String], others: OtherPaths)
    extends KnowledgeReader:

  private val allFiles: Set[StorePath] = files.keySet ++ others.files

  private val allDirectories: Set[StorePath] =
    others.directories ++ (allFiles ++ others.directories).flatMap(path => StoreFiles.parents(path)) + StorePath.root

  private def isVisible(path: StorePath): Boolean =
    at.encloses(path) && !StoreFiles.below(at, path).split('/').exists(StoreFiles.isHidden)

  private object view extends StoreSnapshot:

    val directory: StorePath = at

    val texts: Map[StorePath, String] = files.filter((path, _) => StoreFiles.isMarkdown(path) && isVisible(path))

    val assets: Set[StorePath] = allFiles.filter(path => !StoreFiles.isMarkdown(path) && isVisible(path))

    def existing(paths: Set[StorePath]): OtherPaths < (Abort[HostingException] & Async) =
      OtherPaths(paths.intersect(allFiles), paths.intersect(allDirectories))

  def snapshot: StoreSnapshot < (Abort[HostingException] & Async) =
    if allDirectories.contains(at) then view else Abort.fail(HostingException.DirectoryNotFound(at))
