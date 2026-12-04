/**
 * Decision Records — architectural decisions recorded as prose, with supersession rather than revision.
 *
 * The distinction this rests on, and why it is a third register alongside the two the knowledge base already had:
 *
 *   - An **Intent** is future-tense and has a lifecycle. It answers *should we do this*.
 *   - A **Capability** is present-tense and has no lifecycle. It answers *what does the system do*.
 *   - A **Decision Record** is past-tense and immutable. It answers *why is it shaped this way* — including which
 *     alternatives were rejected and under what condition the decision should be revisited.
 *
 * The immutability is the point, and it is what separates a Decision Record from a Design Note. A Design Note is
 * updated as understanding improves. A Decision Record is not: once made, it is superseded by a later record rather
 * than edited, so that the reasoning available at the time survives even after the conclusion changes. That is why
 * `supersedes`/`superseded_by` are modelled here and checked for mutual consistency.
 *
 * Records are found by `type: Decision Record` wherever they sit — no bundle marker, no configuration. Ids come from
 * the filename prefix, matching how intent ids work, so the id and the file can never disagree.
 */

import kyo.*
import morphir.knowledge.hosting.RecordProfile
import morphir.knowledge.okf.{FoundRecords, RecordId}
import java.time.LocalDate

enum DecisionState:
  case Proposed, Accepted, Superseded, Withdrawn

  /** A decision that no longer governs. Readers should follow it to whatever replaced it. */
  def isRetired: Boolean = this match
    case Superseded | Withdrawn => true
    case _                      => false

object DecisionState:
  val all: Seq[DecisionState]                 = values.toSeq
  def parse(s: String): Option[DecisionState] = all.find(_.toString.equalsIgnoreCase(s.trim))
  def names: String                           = all.map(_.toString).mkString(", ")

  /** Display order: what governs now, then what used to. */
  val displayOrder: Seq[DecisionState] = Seq(Accepted, Proposed, Superseded, Withdrawn)

/**
 * The `type` value that marks a concept as a decision record.
 *
 * Defined in [[KbRegisters]] rather than here: discovering by `type:` claims that string knowledge-base wide, and the
 * vendoring engine has to know the same set to keep a manifest from injecting it into somebody else's document.
 */
object DecisionType:
  val Name: String = KbRegisters.DecisionRecord

case class Decision(doc: Doc, bundle: String):
  private def fm = doc.fm

  /** The id of the register, when the file name starts with one. */
  def recordId: Maybe[RecordId] = KbRecords.id(RecordProfile.decisions, doc)

  /** The id as text, e.g. `0004` from `0004-bridge-nothing.md`. Empty when there is none. */
  def id: String                   = recordId.fold("")(_.show)
  def slug: String                 = doc.name.stripSuffix(".md")
  def title: String                = doc.displayTitle
  def description: Option[String]  = fm.description
  def state: Option[DecisionState] = fm.str("state").flatMap(DecisionState.parse)
  def decided: Option[LocalDate]   = date("decided")

  /** The ids of the entries. `4`, `0004` and `0004-some-slug` are the same one. */
  def supersedes: List[String] =
    fm.strList("supersedes").map(raw => KbRecords.idIn(RecordProfile.decisions, raw).fold(raw.trim)(_.show))

  /** As written: a path to the successor, or a legacy id. */
  def supersededBy: Option[String] = fm.supersededBy
  def reason: Option[String]       = fm.str("reason")
  def tags: List[String]           = fm.tags

  private def date(key: String): Option[LocalDate] =
    fm.str(key).flatMap(s =>
      try Some(LocalDate.parse(s.trim))
      catch case _: Exception => None
    )

object KbDecision:

  def decisions(kb: Kb): Seq[Decision] =
    kb.concepts.collect {
      case (b, d) if d.fm.`type`.exists(_.equalsIgnoreCase(DecisionType.Name)) => Decision(d, b.label)
    }.sortBy(d => (d.bundle, d.recordId.toOption, d.slug))

  def decisionsIn(kb: Kb, bundle: String): Seq[Decision] =
    decisions(kb).filter(_.bundle == bundle)

  /**
   * The records that an id or a file name names, in all bundles or in one.
   *
   * An id is unique in its bundle and not in the knowledge base, so `0001` can name several records. A command does not
   * take the first one, because that could be an unrelated decision. [[KbRecords]] makes it an error.
   */
  def find(kb: Kb, text: String, bundle: Option[String] = None): FoundRecords[Decision] =
    val all = decisions(kb).filter(d => bundle.forall(b => d.bundle == b || d.bundle.endsWith(s"/$b")))
    RecordProfile.decisions.find(text, Chunk.from(all))(d => KbRecords.names(RecordProfile.decisions, d.doc))

  def wording(text: String): KbRecords.Wording[Decision] =
    KbRecords.Wording(
      none = s"no decision record `$text`",
      several = "decision records. Give a file name, or pass --bundle to choose",
      id = _.id,
      line = d => s"${d.bundle}  ${d.slug}"
    )

  // ---------------------------------------------------------------- rendering

  def renderList(ds: Seq[Decision], json: Boolean): String =
    if json then
      ujson.write(ujson.Arr.from(ds.map(toJson)), indent = 2) + "\n"
    else if ds.isEmpty then "no decision records\n"
    else
      val sb     = StringBuilder()
      val width  = KbRecords.idColumn(ds.map(_.id))
      val indent = " " * (width + 3)
      DecisionState.displayOrder.foreach { st =>
        val group = ds.filter(_.state.contains(st))
        if group.nonEmpty then
          sb ++= s"\n${st.toString} (${group.size})\n"
          group.foreach { d =>
            sb ++= s"  ${d.id.padTo(width, ' ')} ${d.title}\n"
            d.description.foreach(x => sb ++= s"$indent$x\n")
            d.supersededBy.foreach(x => sb ++= s"${indent}superseded by $x\n")
          }
      }
      val unstated = ds.filter(_.state.isEmpty)
      if unstated.nonEmpty then
        sb ++= s"\nNo state (${unstated.size})\n"
        unstated.foreach(d => sb ++= s"  ${d.id.padTo(width, ' ')} ${d.title}\n")
      sb ++= s"\n${ds.size} decision record(s)\n"
      sb.toString

  def renderShow(d: Decision, body: Boolean, json: Boolean): String =
    if json then ujson.write(toJson(d), indent = 2) + "\n"
    else
      val sb = StringBuilder()
      sb ++= s"${d.id} — ${d.title}\n"
      d.description.foreach(x => sb ++= s"$x\n")
      sb ++= s"\nbundle:     ${d.bundle}\n"
      sb ++= s"state:      ${d.state.map(_.toString).getOrElse("(none)")}\n"
      d.decided.foreach(x => sb ++= s"decided:    $x\n")
      if d.supersedes.nonEmpty then sb ++= s"supersedes: ${d.supersedes.mkString(", ")}\n"
      d.supersededBy.foreach(x => sb ++= s"superseded_by: $x\n")
      d.reason.foreach(x => sb ++= s"reason:     $x\n")
      if d.tags.nonEmpty then sb ++= s"tags:       ${d.tags.mkString(", ")}\n"
      sb ++= s"path:       ${d.bundle}:${d.doc.bundlePath}\n"
      if body then sb ++= s"\n${d.doc.body}\n"
      sb.toString

  private def toJson(d: Decision): ujson.Obj =
    ujson.Obj(
      "id"            -> d.id,
      "slug"          -> d.slug,
      "title"         -> d.title,
      "description"   -> d.description.map(ujson.Str(_)).getOrElse(ujson.Null),
      "bundle"        -> d.bundle,
      "path"          -> d.doc.bundlePath,
      "state"         -> d.state.map(s => ujson.Str(s.toString)).getOrElse(ujson.Null),
      "decided"       -> d.decided.map(x => ujson.Str(x.toString)).getOrElse(ujson.Null),
      "supersedes"    -> ujson.Arr.from(d.supersedes.map(ujson.Str(_))),
      "superseded_by" -> d.supersededBy.map(ujson.Str(_)).getOrElse(ujson.Null),
      "reason"        -> d.reason.map(ujson.Str(_)).getOrElse(ujson.Null),
      "tags"          -> ujson.Arr.from(d.tags.map(ujson.Str(_)))
    )
