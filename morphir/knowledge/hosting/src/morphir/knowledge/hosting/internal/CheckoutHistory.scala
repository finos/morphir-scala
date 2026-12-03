package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, PinnedSource, SourceHistory, SourceState}
import morphir.knowledge.okf.StorePath

private[hosting] final class CheckoutHistory(directory: Path, git: String = "git") extends SourceHistory:

  def find(source: PinnedSource): SourceState < (Abort[HostingException] & Async) =
    // The owner and the repository of a pinned source are one normal segment each.
    val checkout = directory / source.owner / source.repository
    val located  = Path.runReadOnly {
      Disk.realDirectory(checkout).map(_.fold(noCheckout)(root =>
        (root / ".git").exists.map(isGit => Present((root, isGit)))
      ))
    }
    Abort.recover[FileSystemException](error => failed(source, error.getMessage))(located).map(
      _.fold(SourceState.NoCheckout: SourceState < (Abort[HostingException] & Async)) { (root, isGit) =>
        for
          commit  <- if isGit then head(source, root) else noCommit
          hasPath <- has(root, source)
        yield SourceState.Checkout(commit, hasPath)
      }
    )

  private val noCheckout: Maybe[(Path, Boolean)] < PathRead = Absent

  private val noCommit: Maybe[String] < (Abort[HostingException] & Async) = Absent

  private def has(root: Path, source: PinnedSource): Boolean < (Abort[HostingException] & Async) =
    // A path that climbs out of the checkout is not a path of the repository.
    source.path.fold(true: Boolean < (Abort[HostingException] & Async))(written =>
      StorePath.parse(written).toMaybe.fold(false: Boolean < (Abort[HostingException] & Async))(path =>
        Disk.contained(root, path).map(_.isDefined)
      )
    )

  private val Commit = "[0-9a-f]{40}|[0-9a-f]{64}".r

  /**
   * The variables name a repository for a process that git starts, such as a hook. They would win over `-C`.
   *
   * A repository without a commit has no head, and git then exits with an error.
   */
  private def head(source: PinnedSource, root: Path): Maybe[String] < (Abort[HostingException] & Async) =
    Abort.recover[CommandException](_ => failed(source, s"`$git` could not be started"))(
      Command(git, "-C", root.toString, "rev-parse", "HEAD")
        .envRemove(Chunk("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR"))
        .textWithExitCode
        .map((out, _) => Maybe(out.trim).filter(Commit.matches))
    )

  private def failed(source: PinnedSource, detail: String): Nothing < Abort[HostingException] =
    Abort.fail(HostingException.HistoryFailed(source.name, detail))
