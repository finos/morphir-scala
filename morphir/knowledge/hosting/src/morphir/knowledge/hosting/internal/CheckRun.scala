package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{CheckPlan, CheckResult, HostingException, MirrorPolicy, SourceHistory, StoreSnapshot}
import morphir.knowledge.okf.*

/** The check of one snapshot at one instant. */
private[hosting] object CheckRun:

  def of(
      snapshot: StoreSnapshot,
      plan: CheckPlan,
      history: SourceHistory,
      now: Instant
  ): CheckResult < (Abort[HostingException] & Async) =
    for
      knowledge <- KnowledgeLoader.load(snapshot, plan.rules.profiles, plan.mirrors)
      sources   <- SourceChecks.findings(knowledge, history)
    yield
      val found = Okf.validateAt(now, knowledge, plan.rules).findings ++ sources
      CheckResult(knowledge, Report(found.filter(applies(knowledge, plan.mirrors))))

  /** The file that a finding is about. */
  def fileOf(knowledge: Knowledge, finding: Finding): Maybe[StorePath] =
    finding.subject match
      case FindingSubject.Document(key)                                                      => knowledge.pathOf(key)
      case FindingSubject.Stray(path)                                                        => Present(path)
      case FindingSubject.Configuration | FindingSubject.Pack(_) | FindingSubject.Profile(_) => Absent

  private def applies(knowledge: Knowledge, mirrors: MirrorPolicy)(finding: Finding): Boolean =
    mirrors.rules.contains(finding.rule) || !fileOf(knowledge, finding).exists(mirrors.covers)
