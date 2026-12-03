package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{MirrorPolicy, RecordProfile}
import morphir.knowledge.hosting.internal.RecordRules.*
import morphir.knowledge.okf.*

private[hosting] final class DecisionRules(mirrors: MirrorPolicy):

  private val register: Register = RecordProfile.decisions

  def rules: Chunk[Rule] = Chunk(
    rule("decision-no-id", Severity.Error)(each(noId)),
    rule("decision-duplicate-id", Severity.Error)(each(duplicateIds(_, "decision"))),
    rule("decision-prefix-unregistered", Severity.Error)(each(unregisteredPrefixes)),
    rule("decision-state-unknown", Severity.Error)(each(unknownState)),
    rule("decision-decided-missing", Severity.Warning)(each(noDate)),
    rule("decision-withdrawn-no-reason", Severity.Error)(each(noReason)),
    rule("decision-superseded-no-successor", Severity.Error)(each(
      missingSuccessor(_, "decision", "A superseded record must say what replaced it, or a reader has nowhere to go.")
    )),
    rule("decision-superseded-unknown", Severity.Error)(each(unknownSuccessor(_, "decision record"))),
    rule("decision-supersedes-unknown", Severity.Error)(each(unknownPredecessor)),
    rule("decision-supersede-not-mutual", Severity.Warning)(each(notMutual))
  )

  private def each(check: BundleRecords => Chunk[Issue])(context: ValidationContext): Chunk[Issue] =
    recordsIn(context, register, mirrors).flatMap(check)

  private def noId(records: BundleRecords): Chunk[Issue] =
    records.records.filter(_.id.isEmpty).map(record =>
      Issue.at(
        record.key,
        "the file name of the decision record does not start with an id",
        Present(1),
        Present("Name it `NNNN-some-words.md` or `PREFIX-NNNN-some-words.md`, such as `0004-use-yaml.md`.")
      )
    )

  private def unknownState(records: BundleRecords): Chunk[Issue] =
    records.records.filter(records.stateOf(_).isEmpty).map(record =>
      Issue.at(
        record.key,
        record.state.fold("the decision record has no `state`")(state => s"`state: $state` is not a known state"),
        lineOf(record.document, "state"),
        Present(s"It is one of ${register.states.map(_.value).mkString(", ")}.")
      )
    )

  private def noDate(records: BundleRecords): Chunk[Issue] =
    records.records.filter(_.document.textOf("decided").flatMap(startOfDay).isEmpty).map(record =>
      Issue.at(
        record.key,
        "the decision record has no valid `decided` date (YYYY-MM-DD)",
        lineOf(record.document, "decided"),
        Present("Without a date, nobody can read the decision in sequence with the others.")
      )
    )

  private def noReason(records: BundleRecords): Chunk[Issue] =
    records.records
      .filter(record =>
        records.stateOf(record).exists(_.value == "Withdrawn") && record.document.textOf("reason").isEmpty
      ).map(record =>
        Issue.at(
          record.key,
          "the withdrawn decision has no `reason`",
          lineOf(record.document, "state"),
          Present("Six months from now, a withdrawal without a reason says nothing.")
        )
      )

  private def unknownPredecessor(records: BundleRecords): Chunk[Issue] =
    records.supersessionIssues.collect { case SupersessionIssue.UnknownPredecessor(record, reference) =>
      Issue.at(
        record.key,
        s"`supersedes: ${reference.written}` names no decision record in ${records.bundle.label.value}",
        lineOf(record.document, "supersedes"),
        Present("Write the id, such as `0004`, or the complete file name without `.md`.")
      )
    }

  private def notMutual(records: BundleRecords): Chunk[Issue] =
    records.supersessionIssues.collect { case SupersessionIssue.OneWay(from, to, missing) =>
      if missing.value == "superseded_by" then
        Issue.at(
          from.key,
          s"this record supersedes ${to.show}, but ${to.show} does not name it in `superseded_by`",
          lineOf(from.document, "supersedes"),
          Present(
            s"Add `state: Superseded`, `status: deprecated` and `superseded_by: ${from.key.path}` to `${to.key.path}`."
          )
        )
      else
        Issue.at(
          from.key,
          s"this record names ${to.show} in `superseded_by`, but ${to.show} does not list ${from.show} in `${missing.value}`",
          lineOf(from.document, "superseded_by"),
          Present(s"Add `${missing.value}: [\"${from.show}\"]` to `${to.key.path}`.")
        )
    }
