package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  BundleLabel,
  Concept,
  DocKey,
  FieldKey,
  Issue,
  PackCheck,
  PackRule,
  Placed,
  Rule,
  Selector,
  Target,
  ValidationContext
}

import java.util.Locale

/** Makes ordinary rules of the rules of a pack. The messages are those of mission-control. */
private[okf] object PackRules:

  private type Selected = (key: DocKey, concept: Concept)

  /**
   * @param scope
   *   the only bundle whose concepts the rule selects. The documents that they link to can be in any bundle.
   */
  def toRule(rule: PackRule, scope: Maybe[BundleLabel] = Absent): Rule =
    Rule(rule.name, rule.severity, context => check(context, rule.check, selected(context, rule.selector, scope)))

  private def selected(context: ValidationContext, selector: Selector, scope: Maybe[BundleLabel]): Chunk[Selected] =
    context.knowledge.concepts.collect {
      case (placed, concept) if scope.forall(_ == placed.label) && selector.matches(placed, concept) =>
        (key = placed.key(concept), concept = concept)
    }

  private def check(context: ValidationContext, check: PackCheck, selected: Chunk[Selected]): Chunk[Issue] =
    check match
      case PackCheck.Require(fields)       => selected.flatMap(require(fields))
      case PackCheck.OneOf(field, allowed) => selected.flatMap(oneOf(field, allowed))
      case PackCheck.Links(to, min, max)   => selected.flatMap(links(context, to, min, max))
      case PackCheck.Unique(field)         => unique(field, selected)
      case PackCheck.Section(heading)      => selected.flatMap(section(heading))

  private def require(fields: Chunk[FieldKey])(document: Selected): Chunk[Issue] =
    fields.filterNot(FieldValues.hasValue(document.concept, _)).map(field =>
      Issue.at(
        document.key,
        s"the concept has no `${field.value}`",
        hint = Present(s"Add `${field.value}` to the frontmatter.")
      )
    )

  private def oneOf(field: FieldKey, allowed: Chunk[String])(document: Selected): Chunk[Issue] =
    val known = allowed.map(lower).toSet
    FieldValues.texts(document.concept, field).filterNot(value => known.contains(lower(value))).map(value =>
      Issue.at(
        document.key,
        s"`${field.value}` is `$value`, which is not one of ${allowed.mkString(", ")}",
        document.concept.lineOfKey(field.value)
      )
    )

  private def links(context: ValidationContext, to: Selector, min: Int, max: Maybe[Int])(
      document: Selected
  ): Chunk[Issue] =
    val linked = context.graph.outbound(document.key).map(_.target).collect { case Target.Document(key) => key }
    val count  = linked.distinct.count(key => find(context, key).exists(to.matches))
    if count >= min && max.forall(count <= _) then Chunk.empty
    else
      val needed = max match
        case Present(`min`) => s"$min"
        case Present(most)  => s"$min to $most"
        case Absent         => s"at least $min"
      Chunk(
        Issue.at(document.key, s"the concept links to $count matching documents, and the rule needs $needed")
      )

  private def find(context: ValidationContext, key: DocKey): Maybe[(Placed, Concept)] =
    context.knowledge.bundle(key.bundle).flatMap(placed => placed.bundle.document(key.path).map((placed, _)))

  private def unique(field: FieldKey, selected: Chunk[Selected]): Chunk[Issue] =
    val owners = selected.flatMap(document =>
      FieldValues.texts(document.concept, field).map(lower).distinct.map(value => (value, document))
    )
    val groups = owners.groupMap((value, _) => value)((_, document) => document)
    owners.collect {
      case (value, document) if groups(value).length > 1 =>
        val others = groups(value).map(_.key).filterNot(_ == document.key)
          .map(other => if other.bundle == document.key.bundle then other.path else other.show)
        Issue.at(
          document.key,
          s"`${field.value}` `$value` is also used by ${others.mkString(", ")}",
          document.concept.lineOfKey(field.value)
        )
    }

  private def section(heading: String)(document: Selected): Chunk[Issue] =
    val headings = MarkdownText.headings(document.concept.body)
    if headings.exists(text => lower(text) == lower(heading.trim)) then Chunk.empty
    else
      Chunk(
        Issue.at(
          document.key,
          s"the concept has no `$heading` section",
          hint = Present(s"Add a heading `$heading`.")
        )
      )

  private def lower(text: String): String = text.toLowerCase(Locale.ROOT)
