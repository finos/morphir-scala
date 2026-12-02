package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  Finding,
  FindingSubject,
  Graph,
  Issue,
  Knowledge,
  Report,
  RuleName,
  RuleSet,
  Severity,
  ValidationConfig,
  ValidationContext,
  Vocabulary
}

private[okf] object Engine:

  /** A rule that the engine itself reports. The configuration applies to it as to any other rule. */
  private final case class OwnRule(name: RuleName, severity: Severity)

  private val UnknownRule = OwnRule(RuleName.builtin("validation-config-unknown-rule"), Severity.Warning)

  private val OwnRules: Chunk[OwnRule] = Chunk(UnknownRule)

  def run(now: Instant, knowledge: Knowledge, ruleSets: Chunk[RuleSet], config: ValidationConfig): Report =
    val context = ValidationContext(knowledge, Graph.build(knowledge), now, Vocabulary.okf, config.options)
    val rules   = ruleSets.flatMap(_.rules)

    def report(name: RuleName, default: Severity)(issues: => Chunk[Issue]): Chunk[Finding] =
      if config.disabled.contains(name) then Chunk.empty
      else
        val severity = config.severities.getOrElse(name, default)
        issues.map(issue => Finding(severity, name, issue.subject, issue.line, issue.message, issue.hint))

    val checked = rules.flatMap(rule => report(rule.name, rule.severity)(rule.check(context)))
    val known   = (OwnRules.map(_.name) ++ rules.map(_.name)).toSet
    val unknown = report(UnknownRule.name, UnknownRule.severity)(unknownRules(config, known))
    Report(checked ++ unknown)

  private def unknownRules(config: ValidationConfig, known: Set[RuleName]): Chunk[Issue] =
    Chunk.from(config.severities.keySet ++ config.disabled -- known).map(name =>
      Issue(
        FindingSubject.Configuration,
        Absent,
        s"the validation config names `${name.value}`, which no active rule set defines"
      )
    )
