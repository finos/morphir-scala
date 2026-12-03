package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.HostingException
import morphir.knowledge.okf.StorePath

/** Questions to the filesystem that keep a path of a document inside a root. */
private[hosting] object Disk:

  enum Kind derives CanEqual:
    case File, Directory

    /** A symbolic link, a socket, or nothing. */
    case Other

  def at(root: Path, path: StorePath): Path = StoreFiles.segments(path).foldLeft(root)(_ / _)

  /** Whether `path` is `root` or is below it. Both must be real paths, because this compares only their segments. */
  def encloses(root: Path, path: Path): Boolean = path.parts.take(root.parts.length) == root.parts

  /** Runs a read. A failure names the path of the store, and not where the store is on this disk. */
  def reading[A](path: StorePath)(read: => A < PathRead): A < (Abort[HostingException] & Async) =
    Abort.recover[FileSystemException](error => Abort.fail(HostingException.ReadFailed(path, error.getMessage)))(
      Path.runReadOnly(read)
    )

  /** The real path of a directory, when there is one. It can be behind a symbolic link. */
  def realDirectory(at: Path): Maybe[Path] < PathRead =
    at.isDirectory.map {
      case true  => at.realPath.map(Present(_))
      case false => Absent
    }

  /** What is at a path itself, without following a symbolic link there. */
  def kindOf(at: Path, path: StorePath): Kind < (Abort[HostingException] & Async) =
    reading(path) {
      at.isSymbolicLink.map {
        case true  => Kind.Other
        case false => followed(at)
      }
    }

  /**
   * What is at a path below a real root after all symbolic links are resolved. It is absent when there is nothing, or
   * when it is outside the root.
   */
  def contained(root: Path, path: StorePath): Maybe[Kind] < (Abort[HostingException] & Async) =
    val located = Disk.at(root, path)
    val found   = Path.runReadOnly {
      located.exists.map {
        case true  => located.realPath.map(real => if encloses(root, real) then followed(real) else Kind.Other)
        case false => Kind.Other
      }
    }
    Abort.run[FileSystemException](found).map {
      case Result.Success(Kind.Other) => Absent
      case Result.Success(kind)       => Present(kind)
      // The path of a link can be any text, so one that no file can have is as good as one that is not there.
      case Result.Failure(_: FileNotFoundException | _: FileInvalidPathException) => Absent
      case Result.Failure(error) => Abort.fail(HostingException.ReadFailed(path, error.getMessage))
      case Result.Panic(error)   => Abort.panic(error)
    }

  private def followed(at: Path): Kind < PathRead =
    at.isDirectory.map {
      case true  => Kind.Directory
      case false => at.isRegularFile.map(isFile => if isFile then Kind.File else Kind.Other)
    }
