package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.okf.{Concept, FieldKey, RecordId}
import morphir.langkit.markdown.MdNode

/** The names of a record before and after it gets a new id. The file names are without `.md`. */
private[hosting] final case class Renaming(
    oldId: RecordId,
    newId: RecordId,
    oldName: String,
    newName: String,
    newPath: String
)

/**
 * Finds the places in one document that name the record.
 *
 * It changes only what it can place exactly: a file name in an inline link, and a complete value in the lines of a
 * frontmatter key. It leaves every other form, and the comparison of all references finds those.
 */
private[hosting] final class NewIdEdits(source: SourceText, document: Concept, renaming: Renaming):

  import renaming.*

  /** The edits for the references of the document, which are in its order and all name the record. */
  def references(found: Chunk[Reference]): Chunk[TextEdit] =
    val links = found.flatMap(reference =>
      reference.form match
        case Written.InLink(node) => link(node, reference)
        case _                    => Chunk.empty
    )
    val fields = found.filter(_.form.key.isDefined).distinctBy(reference => (reference.form.key, reference.text))
    links ++ fields.flatMap { reference =>
      val times = found.count(other => other.form.key == reference.form.key && other.text == reference.text)
      reference.form.key.toChunk.flatMap(field(_, reference, times))
    }

  /** The id at the start of the first heading. */
  def heading: Chunk[TextEdit] =
    MarkdownNodes.firstHeading(document.body).flatMap(_.children.headMaybe) match
      case Present(text: MdNode.Text) =>
        words(text, oldId.show, newId.show).filter(edit => text.span.exists(_.start == edit.start))
      case _ => Chunk.empty

  /** The key with the ids that the record had, and the id that it loses. */
  def formerIds(key: FieldKey): Chunk[TextEdit] =
    val ids  = (document.texts(key) :+ oldId.show).map(id => s"\"${id.replace("\\", "\\\\").replace("\"", "\\\"")}\"")
    val line = s"${key.value}: ${ids.mkString("[", ", ", "]")}"
    val last = endOfFrontmatter
    document.lineOfKey(key.value) match
      case Present(start) => Chunk(TextEdit(source.startOf(start), source.endOf(lastLineOf(start)), line))
      case Absent         =>
        last.toChunk.map(fence => TextEdit(source.startOf(fence), source.startOf(fence), line + source.lineEnding))

  /** The line of the fence after the frontmatter. */
  private lazy val endOfFrontmatter: Maybe[Int] =
    if !document.hasFrontmatterBlock then Absent
    else Maybe.fromOption((2 to source.lineCount).find(number => source.line(number).stripTrailing == "---"))

  /** The last line of the value of a key. Its other lines are indented, or are the entries of a list. */
  private def lastLineOf(key: Int): Int =
    val after = (key + 1 until endOfFrontmatter.getOrElse(key + 1)).map(number => (number, source.line(number)))
      .takeWhile((_, text) => text.isBlank || text.startsWith(" ") || text.startsWith("\t") || text.startsWith("-"))
    after.filterNot((_, text) => text.isBlank).lastOption.map((number, _) => number).getOrElse(key)

  /** The destination of an inline link, and the old name and id in its text. */
  private def link(node: MdNode.Link, reference: Reference): Chunk[TextEdit] =
    val destination =
      for
        last <- node.children.lastMaybe
        span <- last.span
        at   <- destinationAfter(span.end)
        if source.text.startsWith(reference.text, at)
        edit <- fileName(reference.path, at)
      yield edit
    destination.toChunk.flatMap(edit =>
      edit +: node.children.flatMap(MarkdownNodes.descendants).flatMap(inner =>
        words(inner, oldName, newName) ++ words(inner, oldId.show, newId.show)
      )
    )

  private val Opening = "\\]\\(\\s*<?".r

  private def destinationAfter(text: Int): Maybe[Int] =
    Maybe.fromOption(Opening.findPrefixMatchOf(source.text.substring(text)).map(found => text + found.end))

  /** The old file name at the end of a path, which starts at `at`. */
  private def fileName(path: String, at: Int): Maybe[TextEdit] =
    renamed(path).map(_ => TextEdit(at + path.length - s"$oldName.md".length, at + path.length, s"$newName.md"))

  private def renamed(path: String): Maybe[String] =
    val directory = path.stripSuffix(s"$oldName.md")
    if directory != path && (directory.isEmpty || directory.endsWith("/")) then Present(s"$directory$newName.md")
    else Absent

  /** The old word in the characters of a text or of a code span. */
  private def words(node: MdNode, old: String, replacement: String): Chunk[TextEdit] =
    node match
      case _: MdNode.Text | _: MdNode.InlineCode =>
        node.span.toChunk.flatMap(span =>
          SourceText.wordsIn(source.text.substring(span.start, span.end), old)
            .map(at => TextEdit(span.start + at, span.start + at + old.length, replacement))
        )
      case _ => Chunk.empty

  /** Every place of a value in the lines of its key, when those are as many as the document has references with it. */
  private def field(key: String, reference: Reference, times: Int): Chunk[TextEdit] =
    val replacement = reference.form match
      case Written.ById("superseded_by") => Present(newPath)
      case Written.ById(_)               => Present(newId.show)
      case Written.ByName(_)             => Present(newName)
      case Written.ByPath(_)             => renamed(reference.path).map(_ + reference.suffix)
      case Written.InLink(_)             => Absent
    val edits =
      for
        text  <- replacement
        first <- document.lineOfKey(key)
        start = source.startOf(first) + source.line(first).indexOf(':') + 1
        value = source.text.substring(start, source.endOf(lastLineOf(first)))
        found = SourceText.occurrences(value, reference.text).filter(isComplete(value, _, reference.text.length))
        if found.length == times
      yield found.map(at => TextEdit(start + at, start + at + reference.text.length, text))
    edits.getOrElse(Chunk.empty)

  private def isComplete(value: String, start: Int, length: Int): Boolean =
    val end = start + length
    (start == 0 || " \t\r\n[{,\"'".contains(value.charAt(start - 1))) &&
    (end == value.length || " \t\r\n]},\"'".contains(value.charAt(end)))
