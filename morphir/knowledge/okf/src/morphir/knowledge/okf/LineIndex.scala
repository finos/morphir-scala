package morphir.knowledge.okf

import kyo.*

import scala.annotation.tailrec

/** The offset at which each line of a source starts, so that a span can be reported as a line number. */
opaque type LineIndex = Chunk[Int]

object LineIndex:

  given CanEqual[LineIndex, LineIndex] = CanEqual.derived

  /** The index of a source with one line. */
  val empty: LineIndex = Chunk(0)

  /** Indexes a source. A line ends at `\n`, `\r\n` or a lone `\r`, as in CommonMark. */
  def of(source: String): LineIndex =
    val starts = source.indices.iterator.collect {
      case at if source.charAt(at) == '\n'                                     => at + 1
      case at if source.charAt(at) == '\r' && !source.startsWith("\n", at + 1) => at + 1
    }
    Chunk.from(Iterator.single(0) ++ starts)

  extension (index: LineIndex)

    /** The line, counted from 1, that holds the character at `offset`. */
    def lineOf(offset: Int): Int =
      // The last start that is not after `offset` is in `[low, high)`.
      @tailrec def loop(low: Int, high: Int): Int =
        if high - low <= 1 then low + 1
        else
          val middle = (low + high) >>> 1
          if index(middle) <= offset then loop(middle, high) else loop(low, middle)
      loop(0, index.length)
