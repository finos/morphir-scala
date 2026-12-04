package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.LineChange
import morphir.knowledge.okf.StorePath

/** A change of the characters from `start` up to, and without, `end`. */
private[hosting] final case class TextEdit(start: Int, end: Int, text: String) derives CanEqual

/** The text of a file with its lines, counted from 1. A line ends at `\n`, `\r\n` or a lone `\r`, as in CommonMark. */
private[hosting] final class SourceText(val text: String):

  private val starts: Chunk[Int] = Chunk.from(Iterator.single(0) ++ text.indices.iterator.collect {
    case at if text.charAt(at) == '\n'                                   => at + 1
    case at if text.charAt(at) == '\r' && !text.startsWith("\n", at + 1) => at + 1
  })

  def lineCount: Int = starts.length

  def startOf(line: Int): Int = starts(line - 1)

  /** The offset after the last character of a line, without its line ending. */
  def endOf(line: Int): Int =
    val next = if line < lineCount then startOf(line + 1) else text.length
    text.lastIndexWhere(char => char != '\n' && char != '\r', next - 1).max(startOf(line) - 1) + 1

  def line(number: Int): String = text.substring(startOf(number), endOf(number))

  def lines: Chunk[String] = Chunk.from(1 to lineCount).map(line)

  /** The line ending of the file, as its first line has it. */
  def lineEnding: String = if lineCount == 1 then "\n" else text.substring(endOf(1), startOf(2))

  def lineAt(offset: Int): Int = starts.lastIndexWhere(_ <= offset) + 1

  /** The text with all edits. Two edits have no character in common. */
  def edited(edits: Chunk[TextEdit]): String =
    edits.sortBy(edit => (edit.start, edit.end)).foldRight(text)((edit, rest) =>
      rest.substring(0, edit.start) + edit.text + rest.substring(edit.end)
    )

  /**
   * What the edits do to each line. An edit inside lines changes those, and one that has a complete line and no old
   * characters adds it.
   */
  def changes(file: StorePath, edits: Chunk[TextEdit]): Chunk[LineChange] =
    val (added, inside) = edits.partition(edit => edit.start == edit.end && edit.start == startOf(lineAt(edit.start)))
    val additions       =
      added.map(edit => (lineAt(edit.start), Chunk.empty[String], SourceText(edit.text).lines.filter(_.nonEmpty)))
    val changed = Chunk.from(inside.groupBy(edit => lineAt(edit.start))).map { (first, here) =>
      val last  = here.map(edit => lineAt(edit.end)).max
      val start = startOf(first)
      val next  = SourceText(text.substring(start, endOf(last)))
        .edited(here.map(edit => edit.copy(start = edit.start - start, end = edit.end - start)))
      (first, Chunk.from(first to last).map(line), SourceText(next).lines)
    }
    (additions ++ changed).sortBy((first, before, _) => (first, before.length))
      .foldLeft((0, Chunk.empty[LineChange])) { case ((shift, done), (first, before, after)) =>
        (shift + after.length - before.length, done :+ LineChange(file, first + shift, before, after))
      }._2

private[hosting] object SourceText:

  /**
   * The offsets at which a text is a word. A hyphen and an underscore belong to a word, so `0036` is not one in
   * `KB-0036` or in `0036-host`.
   */
  def wordsIn(text: String, word: String): Chunk[Int] =
    def isPart(at: Int): Boolean =
      at >= 0 && at < text.length &&
        (text.charAt(at).isLetterOrDigit || text.charAt(at) == '-' || text.charAt(at) == '_')
    occurrences(text, word).filter(at => !isPart(at - 1) && !isPart(at + word.length))

  def occurrences(text: String, part: String): Chunk[Int] =
    if part.isEmpty then Chunk.empty
    else Chunk.from(Iterator.iterate(text.indexOf(part))(at => text.indexOf(part, at + 1)).takeWhile(_ >= 0))
