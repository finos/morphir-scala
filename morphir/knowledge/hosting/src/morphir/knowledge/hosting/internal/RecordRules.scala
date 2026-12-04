package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.MirrorPolicy
import morphir.knowledge.okf.*

/** The rules that do not depend on the register, and what the rules of both registers have in common. */
private[hosting] final class RecordRules(registers: Chunk[Register], mirrors: MirrorPolicy):

  import RecordRules.*

  def rules: Chunk[Rule] = Chunk(
    rule("record-prefix-invalid", Severity.Error)(invalidPrefix),
    rule("superseded-by-id", Severity.Warning)(supersededById)
  )

  /** Every register here has the same key for prefixes, and an index must give a finding one time. */
  private def invalidPrefix(context: ValidationContext): Chunk[Issue] =
    for
      placed <- context.knowledge.bundles
      index  <- placed.bundle.index.toChunk
      entry  <- registers.flatMap(_.in(placed).prefixes.malformed).distinct
    yield Issue.at(
      placed.key(index),
      s"the entry `$entry` of `record_prefixes` is not a prefix with a text",
      lineOf(index, "record_prefixes"),
      Present("Write `PREFIX: What it is for`. A prefix is two or more upper-case letters or digits, such as `UI`.")
    )

  private def supersededById(context: ValidationContext): Chunk[Issue] =
    for
      register  <- registers
      records   <- recordsIn(context, register, mirrors)
      record    <- records.records
      reference <- records.successor(record).toChunk
      if reference.form == ReferenceForm.ById && reference.target != ReferenceTarget.Unresolved
    yield
      val paths = reference.target.records.map(named => s"`superseded_by: ${named.key.path}`").mkString(" or ")
      Issue.at(
        record.key,
        s"`superseded_by: ${reference.written}` is a record id, and OKF reads the value as a path; write $paths",
        lineOf(record.document, "superseded_by"),
        Present("Ids are accepted for one release only.")
      )

private[hosting] object RecordRules:

  val conceptKeys: Chunk[KeyDefinition] = Chunk(
    KeyDefinition("state", description = "Where a record is in its lifecycle"),
    KeyDefinition("reason", description = "Why a record was withdrawn or cancelled"),
    KeyDefinition("decided", description = "The day of a decision"),
    KeyDefinition("supersedes", description = "The ids of the decisions that this one replaces"),
    KeyDefinition("former_ids", description = "The ids that a record had before it got its id"),
    KeyDefinition("kind", description = "What sort of work an intent is"),
    KeyDefinition("breaking", description = "Whether an intent breaks compatibility"),
    KeyDefinition("created", description = "The day on which an intent was written"),
    KeyDefinition("state_since", description = "The day on which an intent got its state"),
    KeyDefinition("issue", description = "The GitHub issue of an intent"),
    KeyDefinition("capability", description = "The document that says what an intent produced"),
    KeyDefinition("artifacts", description = "The Package URLs of what an intent shipped"),
    KeyDefinition("implementation_baselines", description = "The commits that an intent was measured against")
  )

  val bundleKeys: Chunk[KeyDefinition] = Chunk(
    KeyDefinition("record_prefixes", description = "The prefixes of record ids in this bundle, with their meaning"),
    KeyDefinition("intent", description = "Whether the bundle has intents"),
    KeyDefinition("system", description = "The Package URL of the system that the intents are about"),
    KeyDefinition("capability_bundle", description = "The label of the bundle with the capabilities"),
    KeyDefinition("stale_after_days", description = "After how many days an active intent is stale")
  )

  def rule(name: String, severity: Severity)(check: ValidationContext => Chunk[Issue]): Rule =
    Rule(RuleName.parse(name).getOrElse(throw IllegalArgumentException(s"`$name` is not a rule name")), severity, check)

  /** The records of each bundle, without those that are copied from another repository. */
  def recordsIn(context: ValidationContext, register: Register, mirrors: MirrorPolicy): Chunk[BundleRecords] =
    context.knowledge.bundles.map(placed =>
      register.in(placed, concept => !context.knowledge.pathOf(placed.key(concept)).exists(mirrors.covers))
    )

  /** The line of a key. Without the key, the finding is about the frontmatter, which starts on line 1. */
  def lineOf(document: Concept, key: String): Maybe[Int] = document.lineOfKey(key).orElse(Present(1))

  private val Day = "\\d{4}-\\d{2}-\\d{2}".r

  /** The start in UTC of a real date in the form `YYYY-MM-DD`. */
  def startOfDay(text: String): Maybe[Instant] =
    val written = text.trim
    if Day.matches(written) then Instant.parse(s"${written}T00:00:00Z").toMaybe else Absent

  extension (document: Concept)

    /** The text of a key, or the first one of its list. */
    def textOf(key: String): Maybe[String] = textsOf(key).headMaybe

    def textsOf(key: String): Chunk[String] =
      FieldKey.parse(key).toMaybe.toChunk.flatMap(document.texts).filter(!_.isBlank)

  /** The findings that both registers have, under the names of each register. */
  def duplicateIds(records: BundleRecords, noun: String): Chunk[Issue] =
    records.duplicates.flatMap((id, sharing) =>
      sharing.map(record =>
        Issue.at(
          record.key,
          s"the $noun id `${id.show}` is used by ${sharing.length} records of ${records.bundle.label.value}",
          Present(1),
          Present("The id is at the start of the file name. Give one of the records another one.")
        )
      )
    )

  def unregisteredPrefixes(records: BundleRecords): Chunk[Issue] =
    records.unregistered.flatMap { record =>
      val index      = s"${records.bundle.label.value}:/index.md"
      val registered = records.prefixes.meanings.map((prefix, _) => s"`${prefix.value}`").mkString(", ")
      val known      = if registered.isEmpty then "it registers none" else s"it registers $registered"
      record.id.flatMap(_.prefix).toChunk.map(prefix =>
        Issue.at(
          record.key,
          s"the id prefix `${prefix.value}` is not registered in `record_prefixes` of $index; $known",
          Present(1),
          Present("Correct the file name, or register the prefix with a text that says what it is for.")
        )
      )
    }

  def missingSuccessor(records: BundleRecords, noun: String, hint: String): Chunk[Issue] =
    records.supersessionIssues.collect { case SupersessionIssue.MissingSuccessor(record) =>
      Issue.at(
        record.key,
        s"the superseded $noun has no `superseded_by`",
        lineOf(record.document, "state"),
        Present(hint)
      )
    }

  def unknownSuccessor(records: BundleRecords, noun: String): Chunk[Issue] =
    records.supersessionIssues.collect { case SupersessionIssue.UnknownSuccessor(record, reference) =>
      Issue.at(
        record.key,
        s"`superseded_by: ${reference.written}` names no $noun in this bundle",
        lineOf(record.document, "superseded_by"),
        Present("Write the path of the record that replaces it, such as `/0043-some-words.md`.")
      )
    }
