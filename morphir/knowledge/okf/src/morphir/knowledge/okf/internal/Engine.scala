package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  BundleLabel,
  Finding,
  FindingSubject,
  Graph,
  Issue,
  Knowledge,
  Profile,
  ProfileFailure,
  Report,
  Rule,
  RuleName,
  RulePlan,
  RuleSet,
  Severity,
  ValidationConfig,
  ValidationContext
}

/**
 * A rule of a run.
 *
 * @param subject
 *   what the finding is about when the check fails
 * @param runs
 *   whether the rule is on for any subject
 * @param severityIn
 *   the severity of a finding about a document of a bundle, or about something else. It is absent where the rule is
 *   off.
 */
private[okf] final case class ScheduledRule(
    subject: FindingSubject,
    rule: Rule,
    runs: Boolean,
    severityIn: Maybe[BundleLabel] => Maybe[Severity]
)

private[okf] object Engine:

  def run(
      now: Instant,
      knowledge: Knowledge,
      ruleSets: Chunk[RuleSet],
      config: ValidationConfig,
      profiles: Chunk[Profile]
  ): Report =
    val definitions = Definitions.read(profiles)
    val adjusted    = config.copy(severities = definitions.severities ++ config.severities)

    def schedule(subject: FindingSubject, rule: Rule): ScheduledRule =
      val severity = if config.disabled.contains(rule.name) then Absent
      else Present(adjusted.severities.getOrElse(rule.name, rule.severity))
      ScheduledRule(subject, rule, severity.isDefined, _ => severity)

    val rules = ruleSets.flatMap(_.rules).map(schedule(FindingSubject.Configuration, _)) ++
      definitions.ruleSets.flatMap((profile, set) => set.rules.map(schedule(profile.subject, _)))
    report(now, knowledge, rules, adjusted, config, profiles, Definitions.Scoped(definitions))

  def run(now: Instant, knowledge: Knowledge, plan: RulePlan): Report =
    val merged = plan.merged
    val found  = report(now, knowledge, merged.rules, plan.config, plan.config, merged.profiles, merged.definitions)
    Report(plan.findings ++ found.findings)

  /**
   * @param config
   *   the configuration for the rules of the engine
   * @param written
   *   the configuration of the caller, whose names must be those of rules
   */
  private def report(
      now: Instant,
      knowledge: Knowledge,
      rules: Chunk[ScheduledRule],
      config: ValidationConfig,
      written: ValidationConfig,
      profiles: Chunk[Profile],
      definitions: Definitions.Scoped
  ): Report =
    val graph   = Graph.build(knowledge, profiles)
    val context = ValidationContext(knowledge, graph, now, definitions.vocabulary, config.options)

    def check(scheduled: ScheduledRule): Chunk[Finding] =
      val name = scheduled.rule.name
      if !scheduled.runs then Chunk.empty
      else
        Guard.run(scheduled.rule.check(context)).foldOrThrow(
          issues =>
            issues.flatMap(issue =>
              scheduled.severityIn(issue.subject.bundle).toChunk.flatMap(OwnRule.findings(name, _, Chunk(issue)))
            ),
          error =>
            val issue = Issue(scheduled.subject, Absent, s"the rule `${name.value}` failed: $error")
            OwnRule.RuleFailed.findings(config, Chunk(issue))
        )

    val failures = definitions.failures ++ knowledge.bundles.flatMap(_.bundle.profileFailures) ++ graph.profileFailures
    val known    = (OwnRule.All.map(_.name) ++ rules.map(_.rule.name)).toSet
    Report(
      rules.flatMap(check) ++
        OwnRule.ProfileInvalid.findings(config, Guard.once(failures).map(invalidProfile)) ++
        OwnRule.ProfileConflict.findings(config, definitions.conflicts.map(conflict)) ++
        OwnRule.UnknownRule.findings(config, unknownRules(written, known))
    )

  private def invalidProfile(failure: ProfileFailure): Issue =
    Issue(
      FindingSubject.Profile(failure.profile),
      Absent,
      s"`${failure.hook.member}` of the profile `${failure.profile}` is not valid: ${failure.message}"
    )

  private def conflict(conflict: KeyConflict): Issue =
    Issue(
      conflict.second.subject,
      Absent,
      s"the profiles `${conflict.first.name}` and `${conflict.second.name}` define the ${conflict.place} `${conflict.key}` differently"
    )

  private def unknownRules(config: ValidationConfig, known: Set[RuleName]): Chunk[Issue] =
    Chunk.from(config.severities.keySet ++ config.disabled -- known).map(name =>
      Issue(
        FindingSubject.Configuration,
        Absent,
        s"the validation config names `${name.value}`, which no active rule set defines"
      )
    )
