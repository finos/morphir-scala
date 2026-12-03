package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.hosting.internal.{DiskReader, MemoryReader}
import morphir.knowledge.okf.{OtherPaths, StorePath}

/**
 * What a host lets an operation read. It gives no way to write.
 *
 * A host can supply its own. An editor, for example, can put its unsaved texts over those on disk.
 */
trait KnowledgeReader:

  /** The knowledge directory now. Every answer of one check comes from one snapshot. */
  def snapshot: StoreSnapshot < (Abort[HostingException] & Async)

/**
 * One view of a store. Its answers should all be about the same moment.
 *
 * A path with a segment that starts with `.`, counted from the directory, belongs neither to the texts nor to the
 * assets, because OKF v0.3 §3.2 excludes it from a bundle.
 */
trait StoreSnapshot:

  /** The directory below which the bundles are. */
  def directory: StorePath

  /** The Markdown files below the directory, with their texts. */
  def texts: Map[StorePath, String]

  /** The other files below the directory. */
  def assets: Set[StorePath]

  /** Those of the paths that exist in the store. A check asks about the targets of links that it cannot resolve. */
  def existing(paths: Set[StorePath]): OtherPaths < (Abort[HostingException] & Async)

object KnowledgeReader:

  /**
   * A reader over texts in memory. It needs no filesystem.
   *
   * @param texts
   *   every file of the store whose text is known, also outside the directory
   * @param others
   *   the files without a text, such as images, and the directories without a file
   */
  def memory(
      directory: StorePath,
      texts: Map[StorePath, String],
      others: OtherPaths = OtherPaths.empty
  ): KnowledgeReader = MemoryReader(directory, texts, others)

  def memoryLayer(
      directory: StorePath,
      texts: Map[StorePath, String],
      others: OtherPaths = OtherPaths.empty
  ): Layer[KnowledgeReader, Any] = Layer(memory(directory, texts, others))

  /**
   * A reader over a directory on disk. On Scala.js it needs Node.
   *
   * It reads only regular files, and goes through no symbolic link below the knowledge directory. A path outside that
   * directory exists only when its real path is inside the store, so a link in a document cannot tell a reader what is
   * elsewhere on the disk. The reader assumes that no untrusted process changes the directory during a check.
   *
   * @param store
   *   the root of the store. It can itself be a symbolic link.
   */
  def disk(store: Path, directory: StorePath): KnowledgeReader = DiskReader(store, directory)

  def diskLayer(store: Path, directory: StorePath): Layer[KnowledgeReader, Any] = Layer(disk(store, directory))
