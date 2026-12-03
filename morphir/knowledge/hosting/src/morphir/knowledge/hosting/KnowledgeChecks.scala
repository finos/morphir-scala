package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.hosting.internal.{KnowledgeLoader, SourceChecks}
import morphir.knowledge.okf.*

/**
 * The trees of a store that are copied from another repository, and the rules that apply to them.
 *
 * Nobody can correct a copy here, so most rules about it only make noise. In such a tree, an `index.md` or a `log.md`
 * is an ordinary document of the copy, and not one of the bundle.
 *
 * @param rules
 *   the rules whose findings about a document in a tree are kept. A list of what to keep does not change when the
 *   library gets a new rule.
 */
final case class MirrorPolicy(trees: Chunk[StorePath] = Chunk.empty, rules: Set[RuleName] = Set.empty)
    derives CanEqual:

  /** Whether a path is in one of the trees. */
  def covers(path: StorePath): Boolean = trees.exists(_.encloses(path))

object MirrorPolicy:

  /** Nothing is a copy. */
  val none: MirrorPolicy = MirrorPolicy()

/**
 * What to check, which is a decision of the host.
 *
 * @param rules
 *   the rules with their severities, and the profiles. See [[morphir.knowledge.okf.RulePlan.merge]].
 * @param asOf
 *   the instant for rules about time. Without one, it is the current time of Kyo's `Clock`.
 */
final case class CheckPlan(rules: RulePlan, mirrors: MirrorPolicy = MirrorPolicy.none, asOf: Maybe[Instant] = Absent)

/**
 * The report of a check, and the documents that it is about.
 *
 * @param knowledge
 *   gives the file of a finding about a document with [[morphir.knowledge.okf.Knowledge.pathOf]]
 */
final case class CheckResult(knowledge: Knowledge, report: Report)

/**
 * The checks of a knowledge base.
 *
 * Next to the rules of the plan, a check compares each source that is pinned to a commit with the [[SourceHistory]] of
 * the host. Those findings are not in the plan, and have fixed severities:
 *   - `source-ref-missing` (information): the host has no checkout of the repository.
 *   - `source-commit-drift` (warning): the checkout is at another commit. A short commit agrees with the one that it
 *     starts.
 *   - `source-path-missing` (warning): the working tree of the checkout does not have the path.
 *
 * A mirrored document gets them only when its [[MirrorPolicy]] has their names.
 */
trait KnowledgeChecks:

  /** Reads the knowledge base and checks it. There is never a report for a part of it: it fails instead. */
  def check(plan: CheckPlan): CheckResult < (Abort[HostingException] & Async)

object KnowledgeChecks:

  def live: KnowledgeChecks < (Env[KnowledgeReader] & Env[SourceHistory]) =
    Env.use[KnowledgeReader](reader => Env.use[SourceHistory](history => Live(reader, history)))

  def layer: Layer[KnowledgeChecks, Env[KnowledgeReader] & Env[SourceHistory]] = Layer(live)

  private final class Live(reader: KnowledgeReader, history: SourceHistory) extends KnowledgeChecks:

    def check(plan: CheckPlan): CheckResult < (Abort[HostingException] & Async) =
      for
        now       <- plan.asOf.map(instant => instant: Instant < Sync).getOrElse(Clock.now)
        snapshot  <- reader.snapshot
        knowledge <- KnowledgeLoader.load(snapshot, plan.rules.profiles, plan.mirrors)
        sources   <- SourceChecks.findings(knowledge, history)
      yield
        val found = Okf.validateAt(now, knowledge, plan.rules).findings ++ sources
        CheckResult(knowledge, Report(found.filter(applies(knowledge, plan.mirrors))))

    private def applies(knowledge: Knowledge, mirrors: MirrorPolicy)(finding: Finding): Boolean =
      val path = finding.subject match
        case FindingSubject.Document(key)                                                      => knowledge.pathOf(key)
        case FindingSubject.Stray(path)                                                        => Present(path)
        case FindingSubject.Configuration | FindingSubject.Pack(_) | FindingSubject.Profile(_) => Absent
      mirrors.rules.contains(finding.rule) || !path.exists(mirrors.covers)
