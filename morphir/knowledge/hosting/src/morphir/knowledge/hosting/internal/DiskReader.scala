package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, KnowledgeReader, StoreSnapshot}
import morphir.knowledge.okf.{OtherPaths, StorePath}

private[hosting] final class DiskReader(store: Path, directory: StorePath) extends KnowledgeReader:

  def snapshot: StoreSnapshot < (Abort[HostingException] & Async) =
    roots.map(real => files(real.directory, directory).map(found => DiskSnapshot(real.store, directory, found)))

  /** The real paths of the store and of the knowledge directory, which is inside it. */
  def roots: (store: Path, directory: Path) < (Abort[HostingException] & Async) =
    Disk.reading(directory) {
      for
        root <- Disk.realDirectory(store)
        base <- Disk.realDirectory(Disk.at(store, directory))
      yield (root, base)
    }.map {
      case (Present(root), Present(base)) if Disk.encloses(root, base) => (store = root, directory = base)
      case (Present(_), Present(_)) => Abort.fail(HostingException.DirectoryOutsideStore(directory))
      case _                        => Abort.fail(HostingException.DirectoryNotFound(directory))
    }

  /** Every regular file below a directory that has no symbolic link and no `.` name on its way. */
  private def files(at: Path, path: StorePath): Chunk[DiskReader.File] < (Abort[HostingException] & Async) =
    Disk.reading(path)(at.list).map { entries =>
      val visible =
        entries.flatMap(entry => entry.name.filterNot(StoreFiles.isHidden).toChunk.map(name => (entry, name)))
      Kyo.foreach(visible)((entry, name) => file(entry, StoreFiles.child(path, name))).map(_.flattenChunk)
    }

  private def file(at: Path, path: StorePath): Chunk[DiskReader.File] < (Abort[HostingException] & Async) =
    Disk.kindOf(at, path).map {
      case Disk.Kind.Directory                           => files(at, path)
      case Disk.Kind.File if StoreFiles.isMarkdown(path) =>
        Disk.reading(path)(at.read).map(text => Chunk((path = path, text = Present(text))))
      case Disk.Kind.File  => Chunk((path = path, text = Absent))
      case Disk.Kind.Other => Chunk.empty
    }

private[hosting] object DiskReader:

  /** A file of the knowledge directory. Only a Markdown file has a text. */
  type File = (path: StorePath, text: Maybe[String])

private final class DiskSnapshot(root: Path, val directory: StorePath, files: Chunk[DiskReader.File])
    extends StoreSnapshot:

  val texts: Map[StorePath, String] = files.flatMap(file => file.text.toChunk.map(text => (file.path, text))).toMap

  val assets: Set[StorePath] = files.filter(_.text.isEmpty).map(_.path).toSet

  def existing(paths: Set[StorePath]): OtherPaths < (Abort[HostingException] & Async) =
    Kyo.foreach(Chunk.from(paths))(path => Disk.contained(root, path).map(found => (path, found))).map { answers =>
      OtherPaths(
        files = answers.collect { case (path, Present(Disk.Kind.File)) => path }.toSet,
        directories = answers.collect { case (path, Present(Disk.Kind.Directory)) => path }.toSet
      )
    }
