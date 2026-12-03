package morphir.knowledge.hosting

import morphir.MorphirException
import morphir.knowledge.okf.{OkfError, StorePath}

/** Why a host could not do its part of an operation. Usable as an exception at a user-facing boundary. */
enum HostingException(message: String) extends MorphirException(message) derives CanEqual:

  /** The knowledge directory is not a directory of the store. */
  case DirectoryNotFound(directory: StorePath)
      extends HostingException(s"the store has no directory `${directory.value}`")

  /** The knowledge directory is outside the store after its symbolic links are resolved. */
  case DirectoryOutsideStore(directory: StorePath)
      extends HostingException(s"the directory `${directory.value}` leads out of the store")

  /** A file or a directory of the store could not be read. */
  case ReadFailed(path: StorePath, detail: String) extends HostingException(s"cannot read `${path.value}`: $detail")

  /** Nothing is known about a repository, because its history could not be read. */
  case HistoryFailed(repository: String, detail: String)
      extends HostingException(s"cannot read the history of $repository: $detail")

  /** The files of the snapshot do not make a set of bundles, for example because a directory name has a `:`. */
  case InvalidKnowledge(error: OkfError) extends HostingException(error.show)
