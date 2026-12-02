package morphir.langkit.markdown.trees

import kyo.*
import kyo.test.*
import morphir.langkit.markdown.{MdExtension, MdNode, MdProfile}
import morphir.langkit.markdown.MdCstNode
import morphir.langkit.markdown.internal.{CstParser, Parser}
import morphir.langkit.trees.{NodeTypeName, QueryableTree}
import morphir.langkit.trees.query.{Matcher, Query, QueryParser}
import morphir.langkit.trees.unist.UnistProjection

/**
 * Both Markdown trees through the langkit trees contract: the AST in mdast vocabulary, the CST in its own.
 *
 * What is pinned: node type names come from total matches and match the vocabulary each view declares; traversal
 * respects child order; the CST's leaf text reassembles the source through the generic contract alone; Unist
 * projections carry positions when a source is supplied and none when it is not, which is what lets generated nodes
 * live in a projected tree.
 */
class MarkdownTreesTests extends Test[Any]:

  import CstQueryableTree.given
  import MdNodeQueryableTree.given

  private val source = "# Title\n\n- item `code`\n"

  private val yamlProfile: MdProfile = MdProfile.commonmark.withYamlFrontmatter

  private val withFrontmatter = "---\ntitle: x\n---\n\n# H\n"

  private def ast: MdNode.Root =
    Parser.parse(source) match
      case Result.Success(document) => document
      case other                    => throw new IllegalStateException(s"parse failed: $other")

  private def typeNames(node: MdNode): Seq[String] =
    NodeTypeName.unwrap(QueryableTree[MdNode].nodeType(node))
      +: QueryableTree[MdNode].children(node).flatMap(typeNames)

  "mdast view" - {

    "names nodes in mdast vocabulary" in {
      val names = typeNames(ast)
      assert(names.head == "root")
      assert(names.contains("heading"))
      assert(names.contains("list"))
      assert(names.contains("listItem"))
      assert(names.contains("inlineCode"))
    }

    "projects to Unist with positions from the source" in {
      val projected = UnistProjection.project[MdNode](ast, Some(source))
      assert(projected.`type` == "root")
      assert(projected.position.exists(_.start.line == 1))
      val heading = projected.children.head
      assert(heading.`type` == "heading")
      assert(heading.position.exists(p => p.start.line == 1 && p.start.column == 1))
    }

    "projects without positions when no source is supplied" in {
      val projected = UnistProjection.project[MdNode](ast)
      assert(projected.position.isEmpty)
      assert(projected.children.forall(_.position.isEmpty))
    }

    "exposes named fields as index sets over the children" in {
      val projected = UnistProjection.project[MdNode](ast)
      assert(projected.data.fields.get("children").exists(_.size == projected.children.size))
    }
  }

  "cst view" - {

    "names nodes in CST vocabulary" in {
      val cst   = CstParser.parse(source)
      val names =
        def walk(node: MdCstNode): Seq[String] =
          NodeTypeName.unwrap(QueryableTree[MdCstNode].nodeType(node))
            +: QueryableTree[MdCstNode].children(node).flatMap(walk)
        walk(cst)
      assert(names.head == "document")
      assert(names.contains("atxHeading"))
      assert(names.contains("bulletList"))
      assert(names.contains("codeSpan"))
      assert(names.contains("token"))
    }

    "reassembles the source from leaf text through the generic contract" in {
      val cst                             = CstParser.parse(source)
      def leaves(node: MdCstNode): String =
        QueryableTree[MdCstNode].text(node) match
          case Some(text) => text
          case None       => QueryableTree[MdCstNode].children(node).map(leaves).mkString
      assert(leaves(cst) == source)
    }

    "projects to Unist with faithful positions" in {
      val projected = UnistProjection.project[MdCstNode](CstParser.parse(source), Some(source))
      assert(projected.`type` == "document")
      assert(projected.position.exists(p => p.start.offset.contains(0) && p.end.offset.contains(source.length)))
    }
  }

  "frontmatter" - {

    "names the yaml block in each view's own vocabulary" in {
      val root = Parser.parse(withFrontmatter)(using yamlProfile) match
        case Result.Success(document) => document
        case other                    => throw new IllegalStateException(s"parse failed: $other")
      val first = QueryableTree[MdNode].children(root).head
      assert(NodeTypeName.unwrap(QueryableTree[MdNode].nodeType(first)) == "yaml")

      def walk(node: MdCstNode): Seq[String] =
        NodeTypeName.unwrap(QueryableTree[MdCstNode].nodeType(node))
          +: QueryableTree[MdCstNode].children(node).flatMap(walk)
      assert(walk(CstParser.parse(withFrontmatter)(using yamlProfile)).contains("frontmatter"))
    }
  }

  "footnotes" - {

    val footnotes = MdProfile.commonmark.withExtension(MdExtension.Footnotes)
    val noted     = "a[^q3] *b[^Note]* [^nope]\n\n[^q3]: x\n\n[^note]: y [^q3]\n"

    def query(source: String): Query = QueryParser.parse(source) match
      case parsley.Success(parsed)  => parsed
      case parsley.Failure(message) => throw new IllegalStateException(s"bad query: $message")

    "a query by kind returns each AST reference and definition with its label" in {
      val root       = Parser.parse(noted)(using footnotes).getOrThrow
      val references = Matcher.matches[MdNode](query("(footnoteReference)"), root).map(_.root).toList
      assert(references.collect { case MdNode.FootnoteReference(label, identifier, _) => (label, identifier) } ==
        List(("q3", "q3"), ("Note", "note"), ("q3", "q3")))
      assert(references.size == 3)
      val definitions = Matcher.matches[MdNode](query("(footnoteDefinition)"), root).map(_.root).toList
      assert(definitions.collect { case MdNode.FootnoteDefinition(label, _, _) => label } == List("q3", "note"))
    }

    "a query by kind returns each CST reference and definition with its label" in {
      val document   = CstParser.parse(noted)(using footnotes)
      val references = Matcher.matches[MdCstNode](query("(footnoteReference)"), document).map(_.root).toList
      assert(references.collect { case MdCstNode.FootnoteReference(label, _, _) => label } == List("q3", "Note", "q3"))
      val definitions = Matcher.matches[MdCstNode](query("(footnoteDefinition)"), document).map(_.root).toList
      assert(definitions.collect { case MdCstNode.FootnoteDefinition(label, _, _) => label } == List("q3", "note"))
    }
  }
