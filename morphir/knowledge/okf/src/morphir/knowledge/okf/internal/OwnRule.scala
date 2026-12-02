package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{Finding, Issue, RuleName, Severity, ValidationConfig}

/** A rule that the library reports itself, without a check. The configuration applies to it as to any other rule. */
private[okf] final case class OwnRule(name: RuleName, severity: Severity) derives CanEqual:

  def findings(config: ValidationConfig, issues: Chunk[Issue]): Chunk[Finding] =
    if config.disabled.contains(name) then Chunk.empty
    else OwnRule.findings(name, config.severities.getOrElse(name, severity), issues)

private[okf] object OwnRule:

  // A run reports these.
  val RuleFailed: OwnRule      = OwnRule(RuleName.builtin("rule-failed"), Severity.Error)
  val ProfileInvalid: OwnRule  = OwnRule(RuleName.builtin("profile-invalid"), Severity.Error)
  val ProfileConflict: OwnRule = OwnRule(RuleName.builtin("profile-conflict"), Severity.Error)
  val UnknownRule: OwnRule     = OwnRule(RuleName.builtin("validation-config-unknown-rule"), Severity.Warning)

  // A merge of layers reports these. A pack without layers can give the first one too.
  val PackInvalid: OwnRule     = OwnRule(RuleName.builtin("rule-pack-invalid"), Severity.Error)
  val OverrideRefused: OwnRule = OwnRule(RuleName.builtin("rule-override-refused"), Severity.Warning)
  val RuleDisabled: OwnRule    = OwnRule(RuleName.builtin("rule-disabled"), Severity.Info)

  /** The rules of the merge, which only the policy root can change. */
  val OfMerge: Chunk[OwnRule] = Chunk(OverrideRefused, RuleDisabled, PackInvalid)

  val All: Chunk[OwnRule] = Chunk(RuleFailed, ProfileInvalid, ProfileConflict, UnknownRule) ++ OfMerge

  def findings(name: RuleName, severity: Severity, issues: Chunk[Issue]): Chunk[Finding] =
    issues.map(issue => Finding(severity, name, issue.subject, issue.line, issue.message, issue.hint))
