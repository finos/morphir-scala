package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{MirrorPolicy, RecordProfile}
import morphir.knowledge.hosting.internal.RecordRules.*
import morphir.knowledge.okf.*

import java.util.Locale

private[hosting] final class IntentRules(mirrors: MirrorPolicy):

  import IntentRules.*

  private val register: Register = RecordProfile.intents

  def rules: Chunk[Rule] = Chunk(
    rule("intent-no-system", Severity.Warning)(bundleKey("system", "a Package URL, such as `pkg:maven/group/name`")),
    rule("intent-no-capability-bundle", Severity.Warning)(
      bundleKey("capability_bundle", "the label of the bundle that has the capabilities")
    ),
    rule("intent-state-missing", Severity.Error)(each(unknownState)),
    rule("intent-kind-missing", Severity.Error)(each(unknownKind)),
    rule(
      "intent-created-missing",
      Severity.Error
    )(each(noDate("created", "It says when somebody first wrote it down."))),
    rule("intent-state-since-missing", Severity.Error)(each(noDate("state_since", "Staleness is measured from it."))),
    rule("intent-duplicate-id", Severity.Warning)(each(duplicateIds(_, "intent"))),
    rule("intent-prefix-unregistered", Severity.Error)(each(unregisteredPrefixes)),
    rule("intent-released-no-capability", Severity.Error)(each(noCapability(isVisible = true))),
    rule("intent-released-no-capability-internal", Severity.Warning)(each(noCapability(isVisible = false))),
    rule("intent-capability-malformed", Severity.Error)(each(malformedCapability)),
    rule("intent-capability-unresolved", Severity.Error)(context =>
      records(context).flatMap(unresolvedCapability(context.knowledge, _))
    ),
    rule("intent-cancelled-no-reason", Severity.Error)(each(noReason)),
    rule("intent-superseded-no-successor", Severity.Error)(each(
      missingSuccessor(_, "intent", "Name the intent that replaces it.")
    )),
    rule("intent-superseded-unknown", Severity.Error)(each(unknownSuccessor(_, "intent"))),
    rule("intent-stale", Severity.Warning)(context => records(context).flatMap(stale(context.now, _))),
    rule("intent-artifact-not-purl", Severity.Warning)(each(artifactNotPurl))
  )

  private def records(context: ValidationContext): Chunk[BundleRecords] =
    recordsIn(context, register, mirrors).filter(records => register.appliesTo(records.bundle))

  private def each(check: BundleRecords => Chunk[Issue])(context: ValidationContext): Chunk[Issue] =
    records(context).flatMap(check)

  private def bundleKey(key: String, what: String)(context: ValidationContext): Chunk[Issue] =
    records(context).map(_.bundle).flatMap(placed =>
      placed.bundle.index.filter(_.textOf(key).isEmpty).toChunk.map(index =>
        Issue.at(placed.key(index), s"the intent bundle has no `$key`", Present(1), Present(s"Add $what."))
      )
    )

  private def unknownState(records: BundleRecords): Chunk[Issue] =
    records.records.filter(records.stateOf(_).isEmpty).map(record =>
      Issue.at(
        record.key,
        record.state.fold("the intent has no `state`")(state => s"`state: $state` is not a known state"),
        lineOf(record.document, "state"),
        Present(s"It is one of ${register.states.map(_.value).mkString(", ")}.")
      )
    )

  private def unknownKind(records: BundleRecords): Chunk[Issue] =
    records.records.filter(kindOf(_).isEmpty).map(record =>
      Issue.at(
        record.key,
        record.document.textOf("kind").fold("the intent has no `kind`")(kind => s"`kind: $kind` is not a known kind"),
        lineOf(record.document, "kind"),
        Present(s"It is one of ${(VisibleKinds ++ InternalKinds).mkString(", ")}.")
      )
    )

  private def noDate(key: String, hint: String)(records: BundleRecords): Chunk[Issue] =
    records.records.filter(_.document.textOf(key).flatMap(startOfDay).isEmpty).map(record =>
      Issue.at(
        record.key,
        s"the intent has no valid `$key` date (YYYY-MM-DD)",
        lineOf(record.document, key),
        Present(hint)
      )
    )

  /** Work that a user sees must teach the knowledge base what changed. Other work often has nothing to teach it. */
  private def noCapability(isVisible: Boolean)(records: BundleRecords): Chunk[Issue] =
    in(records, "Released")
      .filter(_.document.textOf("capability").isEmpty)
      .filter(record => kindOf(record).forall(VisibleKinds.contains) == isVisible)
      .map { record =>
        val target = if kindOf(record).contains("spike") then "Design Note" else "Capability"
        val hint   =
          if isVisible then "Add `capability: bundle-label:/path.md`."
          else "This is correct when there is nothing to learn from the work. Name the document when there is."
        Issue.at(
          record.key,
          s"the released intent does not name the $target that it produced",
          lineOf(record.document, "state"),
          Present(hint)
        )
      }

  private def malformedCapability(records: BundleRecords): Chunk[Issue] =
    in(records, "Released").flatMap(record =>
      record.document.textOf("capability").filter(DocumentReference.read(_).isEmpty).toChunk.map(written =>
        Issue.at(
          record.key,
          s"`capability: $written` is not `bundle-label:/path.md`",
          lineOf(record.document, "capability")
        )
      )
    )

  private def unresolvedCapability(knowledge: Knowledge, records: BundleRecords): Chunk[Issue] =
    for
      record    <- in(records, "Released")
      reference <- record.document.textOf("capability").flatMap(DocumentReference.read).toChunk
      problem   <- reference.problemIn(knowledge).toChunk
    yield Issue.at(record.key, problem, lineOf(record.document, "capability"))

  private def noReason(records: BundleRecords): Chunk[Issue] =
    in(records, "Cancelled").filter(_.document.textOf("reason").isEmpty).map(record =>
      Issue.at(
        record.key,
        "the cancelled intent has no `reason`",
        lineOf(record.document, "state"),
        Present("Six months from now, a cancellation without a reason says nothing.")
      )
    )

  /** A backlog is meant to wait, so only the states in which somebody works on the intent can be stale. */
  private def stale(now: Instant, records: BundleRecords): Chunk[Issue] =
    val limit = records.bundle.bundle.index.flatMap(_.textOf("stale_after_days")).flatMap(text =>
      Maybe.fromOption(text.trim.toIntOption)
    ).getOrElse(DefaultStaleAfterDays)
    for
      record <- in(records, "Refinement") ++ in(records, "InProgress")
      state  <- records.stateOf(record).toChunk
      since  <- record.document.textOf("state_since").flatMap(startOfDay).toChunk
      days = (now.toJava.getEpochSecond - since.toJava.getEpochSecond) / SecondsPerDay
      if days > limit
    yield Issue.at(
      record.key,
      s"the intent is in ${state.value} for $days days, and the limit is $limit",
      lineOf(record.document, "state_since"),
      Present("Move it on, or move it back to Backlog and say so.")
    )

  private def artifactNotPurl(records: BundleRecords): Chunk[Issue] =
    records.records.flatMap(record =>
      record.document.textsOf("artifacts").filterNot(_.trim.startsWith("pkg:")).map(artifact =>
        Issue.at(
          record.key,
          s"the artifact `$artifact` is not a Package URL",
          lineOf(record.document, "artifacts"),
          Present("Write it as `pkg:type/namespace/name@version`.")
        )
      )
    )

  private def in(records: BundleRecords, state: String): Chunk[RegisterRecord] =
    records.records.filter(records.stateOf(_).exists(_.value == state))

private[hosting] object IntentRules:

  private val DefaultStaleAfterDays = 60

  private val SecondsPerDay = 24L * 60 * 60

  /** The kinds of work that release notes would show. */
  private val VisibleKinds: Chunk[String] =
    Chunk("feature", "bug", "performance", "security", "deprecation", "removal")

  private val InternalKinds: Chunk[String] = Chunk("refactor", "docs", "test", "build", "spike")

  private def kindOf(record: RegisterRecord): Maybe[String] =
    record.document.textOf("kind").map(_.trim.toLowerCase(Locale.ROOT))
      .filter(kind => VisibleKinds.contains(kind) || InternalKinds.contains(kind))

  /** A document in another bundle, as `bundle-label:/path.md`. The label can be only the last part of a grouped one. */
  private final case class DocumentReference(bundle: String, path: String):

    /** Why the reference names no concept. */
    def problemIn(knowledge: Knowledge): Maybe[String] =
      val complete = knowledge.bundles.filter(_.label.value == bundle).headMaybe
      val found    = complete.orElse(knowledge.bundles.filter(_.label.value.split('/').last == bundle).headMaybe)
      found match
        case Absent =>
          Present(s"there is no bundle `$bundle`; there is ${knowledge.bundles.map(_.label.value).mkString(", ")}")
        case Present(placed) =>
          if placed.bundle.document(path).exists(_.kind == DocKind.Concept) then Absent
          else Present(s"`$bundle:$path` names no concept in ${placed.label.value}")

  private object DocumentReference:

    private val Form = "([^:\\s]+):(/\\S*)".r

    def read(text: String): Maybe[DocumentReference] =
      text.trim match
        case Form(bundle, path) => Present(DocumentReference(bundle, path))
        case _                  => Absent
