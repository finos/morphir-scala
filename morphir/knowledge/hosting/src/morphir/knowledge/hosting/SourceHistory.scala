package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.hosting.internal.CheckoutHistory

import java.net.URLDecoder
import java.nio.charset.StandardCharsets
import scala.util.Try

/**
 * A `sources` entry that names a commit of a GitHub repository, for example
 * `https://github.com/finos/morphir/blob/0123456789/README.md`.
 *
 * @param commit
 *   from 7 to 40 hexadecimal digits
 * @param path
 *   the file or the directory, as it is in the URL after percent-decoding. It is absent for the root of the repository.
 */
final case class PinnedSource private (owner: String, repository: String, commit: String, path: Maybe[String])
    derives CanEqual:

  /** The repository as people write it, for example `finos/morphir`. */
  def name: String = s"$owner/$repository"

object PinnedSource:

  private val Url =
    "https://github\\.com/([A-Za-z0-9][A-Za-z0-9-]*)/([A-Za-z0-9._-]+)/(?:blob|tree)/([0-9a-f]{7,40})(?:/([^?#]*))?(?:[?#].*)?".r

  /** It is absent for any other text, also for an owner or a repository that would climb out of a directory. */
  def parse(resource: String): Maybe[PinnedSource] =
    resource match
      case Url(_, "." | "..", _, _)             => Absent
      case Url(owner, repository, commit, path) =>
        Present(PinnedSource(owner, repository, commit, Maybe(path).map(decoded).filter(_.nonEmpty)))
      case _ => Absent

  /** A `+` is itself in the path of a URL. An escape that is not valid stays as written. */
  private def decoded(path: String): String =
    Try(URLDecoder.decode(path.replace("+", "%2B"), StandardCharsets.UTF_8.name)).getOrElse(path)

/** What a [[SourceHistory]] knows about a [[PinnedSource]]. */
enum SourceState derives CanEqual:

  /** The history has no opinion, so there is nothing to report. */
  case Unknown

  /** The host could have a checkout of the repository, and has none. */
  case NoCheckout

  /**
   * The host has a checkout.
   *
   * @param commit
   *   the commit that is checked out. It is absent when the directory is not a git checkout, or has no commit yet.
   * @param hasPath
   *   whether the path of the source is in the working tree. It is true for a source without a path.
   */
  case Checkout(commit: Maybe[String], hasPath: Boolean)

/** What a host knows about the repositories that sources are pinned to. */
trait SourceHistory:
  def find(source: PinnedSource): SourceState < (Abort[HostingException] & Async)

object SourceHistory:

  /** The history of a host that has no checkouts. It turns the checks of pinned sources off. */
  val none: SourceHistory = new SourceHistory:
    def find(source: PinnedSource): SourceState < (Abort[HostingException] & Async) = SourceState.Unknown

  def noneLayer: Layer[SourceHistory, Any] = Layer(none)

  /**
   * The checkouts at `<owner>/<repository>` below a directory, read with the `git` program. On Scala.js it needs Node.
   *
   * A checkout can be a symbolic link. The path of a source cannot lead out of its checkout.
   */
  def checkouts(directory: Path): SourceHistory = CheckoutHistory(directory)

  def checkoutsLayer(directory: Path): Layer[SourceHistory, Any] = Layer(checkouts(directory))
