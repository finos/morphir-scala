/** The git repository that the knowledge base is in. Every path here is from the root of the repository. */

import kyo.*

/**
 * @param prefix
 *   the directory that holds `kb/`, with a `/` at its end. It is empty when that is the root of the repository.
 */
final case class KbGit(root: Path, prefix: String):

  /** The files below a directory with a change that is not in a commit. A file that git does not know is one. */
  def uncommitted(directory: String): Chunk[String] < (Async & Abort[Throwable]) =
    KbGit.run(root, "status", "--porcelain", "-z", "--no-renames", "--untracked-files=all", "--", literal(directory))
      .map(entries => KbGit.entries(entries).map(_.drop(3)))

  /** Those of the files that git has. */
  def tracked(files: Chunk[String]): Set[String] < (Async & Abort[Throwable]) =
    if files.isEmpty then Set.empty[String]
    else KbGit.run(root, (Seq("ls-files", "-z", "--") ++ files.map(literal))*).map(KbGit.entries(_).toSet)

  /** The tracked text files outside a directory that have one of the texts, in any letter case. */
  def filesWith(texts: Chunk[String], outside: String): Chunk[String] < (Async & Abort[Throwable]) =
    val patterns = texts.flatMap(text => Chunk("-e", text))
    val search   = Seq("grep", "-l", "-z", "-I", "-i", "-F", "--no-color") ++ patterns ++
      Seq("--", ":(top)", s":(top,exclude,literal)$outside")
    // Git exits with 1 when no file has one of them.
    KbGit.run(root, Set(0, 1), search*).map(KbGit.entries)

  /** The lines of a file. Bytes that are not UTF-8 become a replacement character. */
  def lines(file: String): Chunk[String] < (Async & Abort[Throwable]) =
    KbSync.readBytes(at(file)).map(bytes => Chunk.from(String(bytes, "UTF-8").linesIterator))

  /** The command that gives files their committed text again and deletes the new ones. */
  def restoring(changed: Chunk[String], added: Chunk[String]): String =
    val git     = s"git -C ${KbGit.quoted(KbPath.render(root))} --literal-pathspecs"
    val restore = s"$git restore -- ${changed.map(KbGit.quoted).mkString(" ")}"
    val remove  = added.map(file => KbGit.quoted(KbPath.render(at(file)))).mkString(" ")
    if added.isEmpty then restore else s"$restore && rm -f -- $remove"

  private def at(file: String): Path = file.split('/').foldLeft(root)(_ / _)

  private def literal(path: String): String = s":(top,literal)$path"

object KbGit:

  /** The repository that a directory is in, or Absent when there is none, or no git. */
  def of(directory: Path): Maybe[KbGit] < (Async & Abort[Throwable]) =
    Abort.run[Throwable](run(directory, "rev-parse", "--show-toplevel", "--show-prefix")).map {
      case Result.Success(text) =>
        text.linesIterator.toList match
          case root :: prefix => Present(KbGit(Path(root), prefix.mkString))
          case Nil            => Absent
      case _ => Absent
    }

  private def run(directory: Path, arguments: String*): String < (Async & Abort[Throwable]) =
    run(directory, Set(0), arguments*)

  /** The variables name a repository for a process that git starts, such as a hook. They would win over `-C`. */
  private def run(directory: Path, accepted: Set[Int], arguments: String*): String < (Async & Abort[Throwable]) =
    Command(("git" +: "-C" +: KbPath.render(directory) +: arguments)*)
      .envRemove(Chunk("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR", "GIT_PREFIX"))
      .textWithExitCode
      .map { (text, exit) =>
        if accepted.map(Process.ExitCode(_)).contains(exit) then text
        else Abort.fail(RuntimeException(s"`git ${arguments.head}` failed in ${KbPath.render(directory)}: $exit"))
      }

  private def entries(text: String): Chunk[String] = Chunk.from(text.split('\u0000').toSeq).filter(_.nonEmpty)

  /** A word of a POSIX shell. */
  private def quoted(text: String): String =
    if text.matches("[A-Za-z0-9_./-]+") then text else s"'${text.replace("'", "'\\''")}'"
