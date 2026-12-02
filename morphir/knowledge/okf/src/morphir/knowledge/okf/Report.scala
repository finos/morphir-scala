package morphir.knowledge.okf

import kyo.*

/** The findings of a validation run in the order of `Ordering[Finding]`, so equal input gives equal reports. */
final case class Report private (findings: Chunk[Finding]) derives CanEqual:

  def count(severity: Severity): Int = findings.count(_.severity == severity)

  /** Whether there is an error or, in strict mode, a warning. */
  def fails(strict: Boolean = false): Boolean =
    count(Severity.Error) > 0 || (strict && count(Severity.Warning) > 0)

  /** The findings of one rule. */
  def ofRule(name: RuleName): Chunk[Finding] = findings.filter(_.rule == name)

  /**
   * The report for a set of documents, for example the documents of a change and the documents
   * [[Graph.related related]] to them.
   *
   * It has the findings about those documents, and every finding about something else than a document of a bundle.
   */
  def restrict(documents: Chunk[DocKey]): Report =
    val kept = documents.toSet
    new Report(findings.filter(_.subject.document.forall(kept.contains)))

object Report:

  /** Sorts the findings. */
  def apply(findings: Chunk[Finding]): Report = new Report(Chunk.from(findings.sorted))

  /**
   * One report from several, for a caller that validates groups of bundles with different rules. Equal findings merge.
   */
  def merge(reports: Chunk[Report]): Report = Report(Chunk.from(reports.flatMap(_.findings).distinct))
