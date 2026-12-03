import kyo.*
import morphir.knowledge.hosting.MirrorPolicy
import morphir.knowledge.okf
import morphir.knowledge.okf.{Concept, Issue, KeyDefinition, LinkKind, RuleName, RuleSet, ValidationContext}
import morphir.langkit.markdown.MdNode

/**
 * The house rules of this repository, which OKF does not have.
 *
 * Authored documents:
 *   - `concept-no-frontmatter`, `concept-missing-type` (error): an OKF consumer skips such a file. Here it is nearly
 *     always a concept that lost its frontmatter.
 *   - `readme-in-bundle` (error): a `README.md` in a bundle.
 *   - `figure-caption-missing`, `figure-number-out-of-sequence` (warning): a Mermaid diagram or an image on its own has
 *     no caption `**Figure N:** …` directly after it, or the numbers are not 1, 2, 3 in document order.
 *
 * Mirrored documents:
 *   - `concept-missing-type` (error): `kb sync pull` writes the `type`, so its absence means that the import failed.
 *   - `link-broken-upstream` (warning): a relative link that names a file that does not exist. The other links of a
 *     mirrored document are routes of the upstream site.
 */
final class KbPolicy(mirrors: MirrorPolicy) extends okf.Profile:

  def name: String = "kb-policy"

  override def vocabulary: Chunk[KeyDefinition] =
    Chunk(KeyDefinition("kb_upstream", description = "The upstream file that a mirrored concept came from"))

  override def bundleKeys: Chunk[KeyDefinition] =
    Chunk(KeyDefinition("sync", description = "Whether the bundle mirrors an upstream repository"))

  override def ruleSets: Chunk[RuleSet] = Chunk(
    RuleSet(
      name,
      Chunk(
        rule("concept-no-frontmatter", okf.Severity.Error)(noFrontmatter),
        rule("concept-missing-type", okf.Severity.Error)(noType),
        rule("readme-in-bundle", okf.Severity.Error)(readmeInBundle),
        rule("figure-caption-missing", okf.Severity.Warning)(figures(_.noCaption)),
        rule("figure-number-out-of-sequence", okf.Severity.Warning)(figures(_.wrongNumber)),
        rule("link-broken-upstream", okf.Severity.Warning)(brokenUpstream)
      )
    )
  )

  private def rule(name: String, severity: okf.Severity)(check: ValidationContext => Chunk[Issue]): okf.Rule =
    okf.Rule(KbPolicy.ruleName(name), severity, check)

  private def isMirrored(context: ValidationContext, key: okf.DocKey): Boolean =
    context.knowledge.pathOf(key).exists(mirrors.covers)

  private def documents(context: ValidationContext, mirrored: Boolean): Chunk[(okf.DocKey, Concept)] =
    context.knowledge.documents
      .map((placed, document) => (placed.key(document), document))
      .filter((key, _) => isMirrored(context, key) == mirrored)

  private def isSkipped(document: Concept): Boolean = document.kind == okf.DocKind.Skipped

  private def noFrontmatter(context: ValidationContext): Chunk[Issue] =
    documents(context, mirrored = false).collect {
      case (key, document) if isSkipped(document) && !document.hasFrontmatterBlock =>
        Issue.at(
          key,
          "the Markdown file has no frontmatter block: OKF consumers skip it, and repository policy does not allow that",
          Present(1),
          Present("Add frontmatter with at least `type:`, or move the file out of the bundle.")
        )
    }

  private def noType(context: ValidationContext): Chunk[Issue] =
    val authored = documents(context, mirrored = false).collect {
      case (key, document) if isSkipped(document) && document.hasFrontmatterBlock =>
        Issue.at(
          key,
          "the concept has no `type`: OKF consumers skip it, and repository policy does not allow that",
          Present(1),
          Present("Add `type:`, or move the file out of the bundle.")
        )
    }
    val mirrored = documents(context, mirrored = true).collect {
      case (key, document) if isSkipped(document) =>
        Issue.at(
          key,
          "the mirrored concept has no `type`, so its kb frontmatter block is missing or damaged",
          Present(1),
          Present("Run `kb sync pull` again for this bundle.")
        )
    }
    authored ++ mirrored

  private def readmeInBundle(context: ValidationContext): Chunk[Issue] =
    documents(context, mirrored = false).collect {
      case (key, _) if key.path.split('/').last.equalsIgnoreCase("README.md") =>
        Issue.at(
          key,
          "README.md inside a bundle: OKF consumers skip it, so they never read it, and repository policy does not allow that",
          hint = Present("Put bundle orientation in index.md. A README.md belongs to grouping directories only.")
        )
    }

  private def figures(select: KbFigure => Maybe[KbFigure.Problem])(context: ValidationContext): Chunk[Issue] =
    documents(context, mirrored = false)
      .filter((_, document) => document.kind == okf.DocKind.Concept)
      .flatMap((key, document) =>
        KbFigure.in(document).flatMap(select(_).toChunk).map(problem =>
          Issue.at(key, problem.message, problem.line, Present(problem.hint))
        )
      )

  private def brokenUpstream(context: ValidationContext): Chunk[Issue] =
    documents(context, mirrored = true).flatMap((key, _) =>
      context.graph.outbound(key)
        .filter(edge => edge.isBroken && edge.link.kind == LinkKind.Relative && namesFile(edge.link.destination))
        .map(edge =>
          Issue.at(
            key,
            s"the link to `${edge.link.destination}` does not resolve",
            edge.line,
            Present("It is upstream's own link. Fix it there and export, or leave it.")
          )
        )
    )

  private def namesFile(destination: String): Boolean =
    destination.takeWhile(char => char != '#' && char != '?').split('/').filter(_.nonEmpty).lastOption
      .exists(last => last.contains('.') && last != "." && last != "..")

object KbPolicy:

  def ruleName(name: String): RuleName =
    RuleName.parse(name).getOrElse(throw IllegalArgumentException(s"`$name` is not a rule name"))

/**
 * A Mermaid diagram, or a paragraph that has only an image, in document order.
 *
 * The caption is a paragraph directly after the figure that starts with `Figure N:`. The bold form is the convention.
 * Section numbers such as `Figure 2.1` are not supported, so such a caption is out of sequence.
 *
 * @param position
 *   the number that the figure must have, from 1
 * @param caption
 *   the number that the caption has, with its line
 */
final case class KbFigure(label: String, position: Int, line: Maybe[Int], caption: Maybe[(Int, Maybe[Int])]):

  def noCaption: Maybe[KbFigure.Problem] =
    if caption.isDefined then Absent
    else
      Present(KbFigure.Problem(
        s"the $label has no numbered caption",
        line,
        s"Follow the figure with a caption paragraph: `**Figure $position:** <what to notice>`."
      ))

  def wrongNumber: Maybe[KbFigure.Problem] =
    caption.filter((number, _) => number != position).map((number, at) =>
      KbFigure.Problem(
        s"the caption of the $label has the number $number, and this is figure $position of the document",
        at,
        "Number the figures 1, 2, 3 in document order. Section numbers are not supported."
      )
    )

object KbFigure:

  final case class Problem(message: String, line: Maybe[Int], hint: String)

  def in(document: Concept): Chunk[KbFigure] =
    figures(document, document.body.children).zipWithIndex.map((found, index) =>
      KbFigure(found.label, index + 1, found.line, found.caption)
    )

  private type Found = (label: String, line: Maybe[Int], caption: Maybe[(Int, Maybe[Int])])

  /** The figures of some sibling blocks and of the blocks in them, such as list items. */
  private def figures(document: Concept, blocks: Chunk[MdNode]): Chunk[Found] =
    val followers = blocks.drop(1).map(Present(_)) :+ Absent
    blocks.zip(followers).flatMap { (block, next) =>
      labelOf(block) match
        case Present(label) =>
          val caption = captionIn(document, block).orElse(next.flatMap(captionOf(document, _)))
          Chunk((label = label, line = lineOf(document, block), caption = caption))
        case Absent => figures(document, block.childNodes)
    }

  private def labelOf(block: MdNode): Maybe[String] =
    block match
      case code: MdNode.Code if language(code) == "mermaid" => Present("Mermaid diagram")
      case MdNode.Paragraph(children, _)                    =>
        children.headMaybe match
          case Present(_: MdNode.Image) if isBlank(children.drop(1)) || isCaption(children.drop(1)) => Present("image")
          case _                                                                                    => Absent
      case _ => Absent

  private def language(code: MdNode.Code): String =
    code.info.language.map(_.toLowerCase(java.util.Locale.ROOT)).getOrElse("")

  /** A caption on the next line, which is in the same paragraph as the image. */
  private def captionIn(document: Concept, block: MdNode): Maybe[(Int, Maybe[Int])] =
    block match
      case MdNode.Paragraph(children, _) =>
        numberIn(plain(children.drop(1))).map(number =>
          (number, lineOf(document, children.last).orElse(lineOf(document, block)))
        )
      case _ => Absent

  private def captionOf(document: Concept, block: MdNode): Maybe[(Int, Maybe[Int])] =
    block match
      case MdNode.Paragraph(children, _) => numberIn(plain(children)).map(number => (number, lineOf(document, block)))
      case _                             => Absent

  private def isBlank(nodes: Chunk[MdNode]): Boolean = plain(nodes).isBlank

  private def isCaption(nodes: Chunk[MdNode]): Boolean = numberIn(plain(nodes)).isDefined

  private val Caption = """(?s)\s*[Ff]igure\s+(\d{1,9})\s*[:.].*""".r

  private def numberIn(text: String): Maybe[Int] =
    text match
      case Caption(number) => Present(number.toInt)
      case _               => Absent

  private def lineOf(document: Concept, node: MdNode): Maybe[Int] = node.span.map(span => document.lineOf(span.offset))

  private def plain(nodes: Chunk[MdNode]): String =
    nodes.map(node => node.literal.getOrElse("") + plain(node.childNodes)).mkString
