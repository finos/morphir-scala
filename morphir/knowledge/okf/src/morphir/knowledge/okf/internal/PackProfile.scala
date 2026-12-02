package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  FindingSubject,
  Issue,
  KeyDefinition,
  PackError,
  PackLoad,
  PackOrigin,
  Profile,
  Rule,
  RuleName,
  RuleSet,
  Severity
}

/** A pack as a profile, so that validation runs it as it runs code. */
private[okf] final class PackProfile(val load: PackLoad) extends Profile:

  val origin: PackOrigin =
    load match
      case PackLoad.Loaded(pack)       => pack.origin
      case PackLoad.Invalid(origin, _) => origin

  def name: String =
    load match
      case PackLoad.Loaded(pack)       => pack.name
      case PackLoad.Invalid(origin, _) => origin.value

  override def vocabulary: Chunk[KeyDefinition] =
    load match
      case PackLoad.Loaded(pack)  => pack.vocabulary
      case PackLoad.Invalid(_, _) => Chunk.empty

  override def ruleSets: Chunk[RuleSet] =
    val rules = load match
      case PackLoad.Loaded(pack)           => pack.rules.map(PackRules.toRule(_))
      case PackLoad.Invalid(origin, error) =>
        Chunk(Rule(PackProfile.Invalid, Severity.Error, _ => Chunk(PackProfile.invalid(origin, error))))
    Chunk(RuleSet(name, rules))

private[okf] object PackProfile:

  /** The rule that reports a pack that does not parse. */
  val Invalid: RuleName = RuleName.builtin("rule-pack-invalid")

  def invalid(origin: PackOrigin, error: PackError): Issue =
    Issue(FindingSubject.Pack(origin.value), Present(error.line), error.problem.show)

  /** What a finding about a profile is about. */
  def subjectOf(profile: Profile): FindingSubject =
    profile match
      case pack: PackProfile => FindingSubject.Pack(pack.origin.value)
      case _                 => FindingSubject.Profile(Guard.nameOf(profile))
