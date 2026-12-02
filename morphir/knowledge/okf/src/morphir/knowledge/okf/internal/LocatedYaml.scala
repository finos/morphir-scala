package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.LineIndex

import scala.annotation.tailrec

/**
 * A YAML value with the line where each part starts, counted from 1, for a reader that must name the line of a mistake.
 * Mappings keep their entries as written, duplicate keys too. There are no aliases.
 */
private[okf] enum LocatedYaml derives CanEqual:

  /** `plain` says that the text has no quotes and is not a block scalar, so that `true` and `"true"` are different. */
  case Scalar(text: String, plain: Boolean, line: Int)
  case Sequence(items: Chunk[LocatedYaml], line: Int)
  case Mapping(entries: Chunk[LocatedYaml.Entry], line: Int)

  def line: Int

private[okf] object LocatedYaml:

  final case class Entry(key: String, line: Int, value: LocatedYaml) derives CanEqual

  /**
   * Reads one YAML document. An empty text is an empty plain scalar.
   *
   * Kyo 1.0.0-RC7 gives wrong marks to three kinds of node. A node in a flow collection has the position after that
   * collection, the first key of a mapping in a block list (`- name: x`) has the position after its line, and a block
   * scalar has the position after its text. So this does not use the marks. Kyo gives the tree, and one walk over the
   * source finds each node of the tree again, in document order.
   */
  def parse(raw: String): Result[YamlValue.Problem, LocatedYaml] =
    Yaml.parse(raw) match
      case Result.Success(node)  => Locator(raw).locate(node, 0).map(_.part)
      case Result.Failure(error) => Result.fail(YamlValue.problem(raw, error))
      case Result.Panic(error)   => Result.Panic(error)

  /** A part of the value and the offset after it. */
  private type Step[+A] = (part: A, end: Int)

  private type Located[+A] = Result[YamlValue.Problem, Step[A]]

  private final class Locator(raw: String):

    private val lines: LineIndex = LineIndex.of(raw)

    def locate(node: Yaml.Node, from: Int): Located[LocatedYaml] =
      node match
        case Yaml.Node.Scalar(text, meta) =>
          val plain = meta.style == Yaml.ScalarStyle.Plain
          // An absent value has no place in the source, and the next node is not its place.
          val start = if plain && text.isEmpty then from else skip(from)
          val end   = if plain && text.isEmpty then from else afterScalar(text, start)
          Result.succeed((part = Scalar(text, plain, lines.lineOf(start)), end = end))
        case Yaml.Node.Sequence(elements, _) =>
          val start = skip(from)
          all(elements, after('[', start))((element, at) => locate(element, afterDash(skipCommas(at)))).map(items =>
            (part = Sequence(items.part, lines.lineOf(start)), end = afterClosing(start, '[', ']', items.end))
          )
        case Yaml.Node.Mapping(pairs, _) =>
          val start = skip(from)
          all(pairs, after('{', start))((pair, at) => entry(pair, skipCommas(at))).map(entries =>
            (part = Mapping(entries.part, lines.lineOf(start)), end = afterClosing(start, '{', '}', entries.end))
          )
        case Yaml.Node.Alias(_, _) =>
          Result.fail(YamlValue.Problem("aliases are not supported", Present(lines.lineOf(skip(from)))))

    private def entry(pair: (Yaml.Node, Yaml.Node), at: Int): Located[Entry] =
      val (key, value) = pair
      val start        = skip(at)
      key match
        case Yaml.Node.Scalar(text, _) =>
          locate(value, after(':', skip(afterScalar(text, start)))).map(located =>
            (part = Entry(text, lines.lineOf(start), located.part), end = located.end)
          )
        case _ => Result.fail(YamlValue.Problem("a key must be a text", Present(lines.lineOf(start))))

    private def all[A, B](nodes: Chunk[A], from: Int)(locateOne: (A, Int) => Located[B]): Located[Chunk[B]] =
      @tailrec def loop(rest: List[A], done: List[B], at: Int): Located[Chunk[B]] =
        rest match
          case Nil          => Result.succeed((part = Chunk.from(done.reverse), end = at))
          case node :: tail =>
            locateOne(node, at) match
              case Result.Success(located) => loop(tail, located.part :: done, located.end)
              case Result.Failure(problem) => Result.fail(problem)
              case Result.Panic(error)     => Result.Panic(error)
      loop(nodes.toList, Nil, from)

    private def isAt(char: Char, at: Int): Boolean = at < raw.length && raw.charAt(at) == char

    private def isSpace(char: Char): Boolean = char == ' ' || char == '\t' || char == '\n' || char == '\r'

    private def isSpaceAt(at: Int): Boolean = at >= raw.length || isSpace(raw.charAt(at))

    private def after(char: Char, at: Int): Int = if isAt(char, at) then at + 1 else at

    private def afterDash(at: Int): Int = if isAt('-', at) && isSpaceAt(at + 1) then at + 1 else at

    /** A collection has brackets only in flow style. */
    private def afterClosing(start: Int, opening: Char, closing: Char, end: Int): Int =
      if isAt(opening, start) then after(closing, skipCommas(end)) else end

    private def endOf(stop: Char => Boolean, at: Int): Int =
      val end = raw.indexWhere(stop, at)
      if end < 0 then raw.length else end

    private def endOfLine(at: Int): Int = endOf(char => char == '\n' || char == '\r', at)

    /** Skips what can be in front of a node: white space, comments, directives, the mark `---`, tags and anchors. */
    @tailrec private def skip(at: Int): Int =
      if at >= raw.length then at
      else
        val startsLine = at == 0 || raw.charAt(at - 1) == '\n' || raw.charAt(at - 1) == '\r'
        raw.charAt(at) match
          case char if isSpace(char)                                               => skip(at + 1)
          case '#'                                                                 => skip(endOfLine(at))
          case '%' if startsLine                                                   => skip(endOfLine(at))
          case '-' if startsLine && raw.startsWith("---", at) && isSpaceAt(at + 3) => skip(at + 3)
          case '!' if isAt('<', at + 1)                                            => skip(endOf(isSpace, at))
          case '!' | '&' => skip(endOf(char => isSpace(char) || ",[]{}".contains(char), at))
          case _         => at

    @tailrec private def skipCommas(at: Int): Int =
      val next = skip(at)
      if isAt(',', next) then skipCommas(next + 1) else next

    /** This reads the style from the source, because Kyo says that a quoted key is plain. */
    private def afterScalar(text: String, start: Int): Int =
      if isAt('\'', start) then afterSingleQuoted(start + 1)
      else if isAt('"', start) then afterDoubleQuoted(start + 1)
      // The text of a block scalar starts on the line after its indicator.
      else if isAt('|', start) || isAt('>', start) then afterText(text, endOfLine(start))
      else afterText(text, start)

    @tailrec private def afterSingleQuoted(at: Int): Int =
      if at >= raw.length then raw.length
      else if raw.startsWith("''", at) then afterSingleQuoted(at + 2)
      else if raw.charAt(at) == '\'' then at + 1
      else afterSingleQuoted(at + 1)

    @tailrec private def afterDoubleQuoted(at: Int): Int =
      if at >= raw.length then raw.length
      else if raw.charAt(at) == '\\' then afterDoubleQuoted(at + 2)
      else if raw.charAt(at) == '"' then at + 1
      else afterDoubleQuoted(at + 1)

    /** The source has the characters of the text in the same order. Only the white space can be different. */
    private def afterText(text: String, start: Int): Int =
      @tailrec def loop(index: Int, at: Int): Int =
        if index >= text.length || at >= raw.length then at
        else if isSpace(text.charAt(index)) then loop(index + 1, at)
        else if isSpace(raw.charAt(at)) then loop(index, at + 1)
        else if text.charAt(index) == raw.charAt(at) then loop(index + 1, at + 1)
        else at
      loop(0, start)
