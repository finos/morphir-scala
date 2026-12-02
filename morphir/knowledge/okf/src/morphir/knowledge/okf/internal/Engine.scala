package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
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
  RuleSet,
  Severity,
  ValidationConfig,
  ValidationContext,
  Vocabulary
}

private[okf] object Engine:

  /** A rule that the engine itself reports. The configuration applies to it as to any other rule. */
  private final case class OwnRule(name: RuleName, severity: Severity)

  private val RuleFailed      = OwnRule(RuleName.builtin("rule-failed"), Severity.Error)
  private val ProfileInvalid  = OwnRule(RuleName.builtin("profile-invalid"), Severity.Error)
  private val ProfileConflict = OwnRule(RuleName.builtin("profile-conflict"), Severity.Error)
  private val UnknownRule     = OwnRule(RuleName.builtin("validation-config-unknown-rule"), Severity.Warning)

  private val PackInvalid = OwnRule(PackProfile.Invalid, Severity.Error)

  private val OwnRules: Chunk[OwnRule] = Chunk(RuleFailed, ProfileInvalid, ProfileConflict, UnknownRule, PackInvalid)

  def run(
      now: Instant,
      knowledge: Knowledge,
      ruleSets: Chunk[RuleSet],
      config: ValidationConfig,
      profiles: Chunk[Profile]
  ): Report =
    val definitions = Definitions.read(profiles)
    val graph       = Graph.build(knowledge, profiles)
    val vocabulary  = Vocabulary.okf.withKeys(definitions.vocabulary, definitions.bundleKeys)
    val context     = ValidationContext(knowledge, graph, now, vocabulary, config.options)

    def findings(name: RuleName, default: Severity, issues: Chunk[Issue]): Chunk[Finding] =
      if config.disabled.contains(name) then Chunk.empty
      else
        val severity = config.severities.get(name).orElse(definitions.severities.get(name)).getOrElse(default)
        issues.map(issue => Finding(severity, name, issue.subject, issue.line, issue.message, issue.hint))

    def own(rule: OwnRule, issues: Chunk[Issue]): Chunk[Finding] = findings(rule.name, rule.severity, issues)

    def check(source: FindingSubject, rule: Rule): Chunk[Finding] =
      if config.disabled.contains(rule.name) then Chunk.empty
      else
        Guard.run(rule.check(context)).foldOrThrow(
          issues => findings(rule.name, rule.severity, issues),
          error => own(RuleFailed, Chunk(Issue(source, Absent, s"the rule `${rule.name.value}` failed: $error")))
        )

    val rules = ruleSets.flatMap(_.rules).map(rule => (FindingSubject.Configuration, rule)) ++
      definitions.ruleSets.flatMap((profile, set) => set.rules.map(rule => (profile.subject, rule)))
    val failures = definitions.failures ++ knowledge.bundles.flatMap(_.bundle.profileFailures) ++ graph.profileFailures
    val known    = (OwnRules.map(_.name) ++ rules.map((_, rule) => rule.name)).toSet
    Report(
      rules.flatMap(check) ++
        own(ProfileInvalid, Guard.once(failures).map(invalidProfile)) ++
        own(ProfileConflict, definitions.conflicts.map(conflict)) ++
        own(UnknownRule, unknownRules(config, known))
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
