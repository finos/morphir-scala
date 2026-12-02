package morphir.langkit.markdown

import kyo.*
import kyo.test.*
import morphir.langkit.markdown.internal.{Cst, CstParser, Parser}

/** Inputs that once crashed the parser. Every text is a Markdown document, so none may. */
class ParserRobustnessTests extends Test[Any]:

  private val inputs = List(
    "a link destination cut off at a backslash"        -> "[x](\\",
    "a pointy link destination cut off at a backslash" -> "[x](<\\",
    "a link title cut off at a backslash"              -> "[x](y \"\\",
    "a definition destination cut off at a backslash"  -> "[x]: \\",
    "a definition title cut off at a backslash"        -> "[x]: y \"\\",
    "a tab-indented heading in a block quote"          -> ">\t# h\n",
    "a tab-indented heading in a list item"            -> "-\t# h\n",
    "a heading after a tab inside a list item"         -> "- a\n\t# h\n",
    "a tab-indented heading in a nested container"     -> "> -\t# h\n",
    "a tab-indented closed heading in a list item"     -> "- a\n\n\t# h #\n",
    "an empty tab-indented heading in a block quote"   -> ">\t#\n",
    "a tab-indented setext heading in a block quote"   -> ">\ta\n>\t=\n",
    "a tab-indented heading in a two-tab block quote"  -> ">\t\t# h\n"
  )

  private val profiles = List(
    "commonmark" -> MdProfile.commonmark,
    "gfm"        -> MdProfile.gfm,
    "footnotes"  -> MdProfile.gfm.withExtension(MdExtension.Footnotes)
  )

  for
    (profileName, profile) <- profiles
    (name, source)         <- inputs
  do
    s"$profileName: $name" in {
      given MdProfile = profile
      val parsed      = Result.catching[Nothing](Parser.parse(source)).flatten
      assert(parsed.isSuccess, s"$parsed")
      val printed = Result.catching[Nothing](Cst.print(CstParser.parse(source)))
      assert(printed == Result.succeed(source), s"$printed")
    }

  "a heading behind a tab keeps the span of its text" in {
    val source                                 = ">\t# heading\n"
    def textSpans(node: MdNode): Chunk[String] =
      node match
        case MdNode.Text(_, meta) => meta.span.toChunk.map(span => source.substring(span.start, span.end))
        case other                => other.childNodes.flatMap(textSpans)
    assert(Parser.parse(source).map(textSpans) == Result.succeed(Chunk("heading")))
  }
