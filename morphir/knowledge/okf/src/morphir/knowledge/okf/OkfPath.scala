package morphir.knowledge.okf

import kyo.*

import java.nio.charset.StandardCharsets
import scala.annotation.tailrec

/** How a path field, such as `superseded_by`, resolved (OKF v0.3 §6). */
enum PathResolution derives CanEqual:

  /** A normalized path that starts with `/`, the bundle root. Nothing says that a file exists there. */
  case InBundle(path: String)

  /** A file that exists only from the bundle root, in a bundle from an earlier version (§12.1). */
  case RootFallback(path: String)

  /** A path outside the bundle, relative to the bundle root, for example `../shared/glossary.md`. */
  case Escapes(path: String)

  /** A value with a URI scheme, as written. */
  case External(uri: String)

object OkfPath:

  /**
   * Resolves a path field value.
   *
   * A value that starts with `/` resolves from the bundle root, and any other value from the directory of its file. The
   * value is a URI reference, so its query and fragment are dropped and the rest is percent-decoded.
   *
   * @param from
   *   the bundle-relative path of the file that holds the value, with or without a leading `/`
   * @param declared
   *   the `okf_version` of the bundle. The §12.1 root fallback applies to 0.2 or earlier, and to a bundle that declares
   *   none.
   * @param exists
   *   whether the bundle has a file at a path that starts with `/`, as [[PathResolution.InBundle]] holds it
   */
  def resolve(from: String, value: String, declared: Maybe[String], exists: String => Boolean): PathResolution =
    val path = decode(value.takeWhile(char => char != '#' && char != '?'))
    if hasScheme(value) then PathResolution.External(value)
    else if path.isEmpty then fromDirectory(Nil, from)
    else if value.startsWith("/") then fromDirectory(Nil, path)
    else
      fromDirectory(segments(from).dropRight(1), path) match
        case PathResolution.InBundle(found) if !exists(found) && allowsRootFallback(declared) =>
          fromDirectory(Nil, path) match
            case PathResolution.InBundle(rooted) if exists(rooted) => PathResolution.RootFallback(rooted)
            case _                                                 => PathResolution.InBundle(found)
        case resolved => resolved

  private val Scheme = """[A-Za-z][A-Za-z0-9+.-]*:.*""".r

  private def hasScheme(value: String): Boolean = Scheme.matches(value)

  private val Version = """(\d{1,9})\.(\d{1,9})""".r

  private def allowsRootFallback(declared: Maybe[String]): Boolean =
    declared match
      case Absent                         => true
      case Present(Version(major, minor)) => major.toInt == 0 && minor.toInt <= 2
      case Present(_)                     => false

  private[okf] def segments(path: String): List[String] = path.split('/').iterator.filter(_.nonEmpty).toList

  private def fromDirectory(directory: List[String], path: String): PathResolution =
    normalize(directory ++ segments(path)) match
      case outside @ (".." :: _) => PathResolution.Escapes(outside.mkString("/"))
      case inside                => PathResolution.InBundle(inside.mkString("/", "/", ""))

  /** Removes `.` segments and applies `..` segments. The result starts with one `..` for each step above the start. */
  private[okf] def normalize(segments: List[String]): List[String] =
    // `kept` is innermost first. It holds a `..` only for a step above the start.
    @tailrec def loop(rest: List[String], kept: List[String]): List[String] =
      rest match
        case Nil          => kept.reverse
        case "." :: tail  => loop(tail, kept)
        case ".." :: tail =>
          kept match
            case parent :: above if parent != ".." => loop(tail, above)
            case _                                 => loop(tail, ".." :: kept)
        case segment :: tail => loop(tail, segment :: kept)
    loop(segments, Nil)

  private val Encoded = """(?:%[0-9A-Fa-f]{2})+""".r

  /** Decodes before the path is split, so that an encoded `/` or `..` cannot pass as one segment. */
  private def decode(path: String): String =
    Encoded.replaceAllIn(
      path,
      found =>
        val bytes = found.matched.split('%').iterator.filter(_.nonEmpty).map(Integer.parseInt(_, 16).toByte).toArray
        scala.util.matching.Regex.quoteReplacement(String(bytes, StandardCharsets.UTF_8))
    )
