package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.PackProfile

/**
 * What became of the text of a [[RulePack]], so that one invalid pack does not stop the others. mission-control has the
 * same type.
 *
 * A caller that cannot read the file of a pack makes an [[PackLoad.Invalid]] with [[PackProblem.Unreadable]].
 */
enum PackLoad derives CanEqual:
  case Loaded(pack: RulePack)
  case Invalid(origin: PackOrigin, error: PackError)

  /**
   * The profile to validate with. That of a valid pack is [[RulePack.profile]]. That of an invalid one has no
   * vocabulary, and its only rule is `rule-pack-invalid`, an error that has the pack as subject and the line of the
   * problem.
   */
  def profile: Profile = PackProfile(this)

object PackLoad:

  /** Reads a text as [[RulePack.parse]] does. It never fails. */
  def read(origin: PackOrigin, text: String): PackLoad =
    RulePack.parse(origin, text).foldOrThrow(Loaded(_), Invalid(origin, _))
