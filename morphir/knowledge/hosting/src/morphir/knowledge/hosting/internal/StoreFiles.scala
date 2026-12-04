package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.okf.StorePath

/** What both readers say about the paths of a store. */
private[hosting] object StoreFiles:

  def isMarkdown(path: StorePath): Boolean = path.value.endsWith(".md")

  /** OKF v0.3 §3.2 excludes such a file or directory from a bundle. */
  def isHidden(name: String): Boolean = name.startsWith(".")

  /** Whether a path is below the directory, and no name on its way is hidden. */
  def isVisible(directory: StorePath, path: StorePath): Boolean =
    directory.encloses(path) && !below(directory, path).split('/').exists(isHidden)

  def segments(path: StorePath): Chunk[String] = Chunk.from(path.value.split('/')).filter(_.nonEmpty)

  /** The text of a path from a directory that encloses it. It is empty for the directory itself. */
  def below(directory: StorePath, path: StorePath): String =
    path.value.drop(directory.value.length).stripPrefix("/")

  /** The path of an entry of a directory. A file name is one segment, so it cannot climb. */
  def child(directory: StorePath, name: String): StorePath =
    StorePath.parse(s"${directory.value}/$name").getOrElse(directory)

  /** The directories above a path, without the store itself. */
  def parents(path: StorePath): Chunk[StorePath] =
    val all = segments(path)
    Chunk.from(1 until all.length).flatMap(length => StorePath.parse(all.take(length).mkString("/")).toMaybe.toChunk)
