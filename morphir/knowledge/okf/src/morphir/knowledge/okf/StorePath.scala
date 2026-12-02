package morphir.knowledge.okf

import kyo.*

/**
 * A path from the root of the store that holds the bundles of a [[Knowledge]], for example `kb/acme/orders.md`.
 *
 * It is normalized: it has no leading or trailing `/`, and no empty, `.` or `..` segment. The store is whatever the
 * caller loaded the bundles from, such as a repository. The library does not read it.
 *
 * mission-control has the types `StorePath` and `StoreDir` for this. Here the root of the store is a `StorePath` too.
 */
opaque type StorePath = String

object StorePath:

  given CanEqual[StorePath, StorePath] = CanEqual.derived

  given Ordering[StorePath] = Ordering.String

  /** The store itself, which is the root of a bundle that fills the whole store. */
  val root: StorePath = ""

  /** Normalizes a text with `/` between its segments. It fails when the path climbs above the root of the store. */
  def parse(text: String): Result[OkfError, StorePath] =
    normalize(text) match
      case Present(path) => Result.succeed(path)
      case Absent        => Result.fail(OkfError.InvalidStorePath(text))

  private def normalize(text: String): Maybe[StorePath] =
    OkfPath.normalize(OkfPath.segments(text)) match
      case ".." :: _ => Absent
      case segments  => Present(segments.mkString("/"))

  extension (path: StorePath)

    /** The path as text. It is empty for [[root]]. */
    def value: String = path

    /** Whether `other` is this path or is below it. */
    def encloses(other: StorePath): Boolean = path.isEmpty || other == path || other.startsWith(s"$path/")

    /** The directories above this path, the store itself included. */
    private[okf] def ancestors: Chunk[StorePath] =
      val segments = OkfPath.segments(path)
      Chunk.from(segments.indices.map(length => segments.take(length).mkString("/")))

    /** The path at `relative` from this directory. It is absent when it is above the root of the store. */
    private[okf] def resolve(relative: String): Maybe[StorePath] = normalize(s"$path/$relative")

    /** The bundle path, which starts with `/`, of `file`, where this path is the bundle root and encloses `file`. */
    private[okf] def bundlePath(file: StorePath): String = s"/${file.stripPrefix(path).stripPrefix("/")}"
