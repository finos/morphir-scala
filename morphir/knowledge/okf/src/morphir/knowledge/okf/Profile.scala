package morphir.knowledge.okf

import kyo.*

/**
 * Conventions that extend OKF. Every member except the name has a default, so a profile defines only what it adds.
 *
 * A run applies its profiles in the order that the caller gives. The library calls each hook defensively. A hook that
 * throws, or that gives a value that breaks a rule, contributes nothing, and the run continues. The failure is a
 * [[ProfileFailure]], and validation reports it as a `profile-invalid` error.
 *
 * Where a member says that validation reads it, [[RulePlan.merge]] reads it instead when the profile is in a plan.
 *
 * mission-control has the same trait. Its registers, reference fields, templates, options and derived metadata are not
 * part of this library.
 */
trait Profile:

  /** The name in reports. Two profiles of one run must not have the same name. */
  def name: String

  /** The frontmatter keys of concepts that this profile defines. Validation reads it one time. */
  def vocabulary: Chunk[KeyDefinition] = Chunk.empty

  /** The frontmatter keys of a bundle-root `index.md` that this profile defines. Validation reads it one time. */
  def bundleKeys: Chunk[KeyDefinition] = Chunk.empty

  /**
   * Whether the Markdown file at a bundle path, such as `templates/decision.md`, is an asset and not a document.
   *
   * [[Bundle.load]] calls it one time for each Markdown file. One profile that says yes is enough. After a failure, the
   * file is classified without this profile.
   */
  def treatsAsAsset(path: String): Boolean = false

  /**
   * The links that this profile adds to the [[Graph]] for a document, such as links that its frontmatter implies.
   *
   * [[Graph.build]] calls it one time for each readable document. A failure drops the links for that document only.
   */
  def relations(bundle: Placed, document: Concept): Chunk[Link] = Chunk.empty

  /** The rules that run with those of the caller. Validation reads it one time. */
  def ruleSets: Chunk[RuleSet] = Chunk.empty

  /**
   * The severities that this profile prefers, by rule name. Validation reads it one time, and checks the names.
   *
   * The [[ValidationConfig]] of the caller wins over a profile, and the first profile wins over the next ones.
   */
  def severities: Chunk[(String, Severity)] = Chunk.empty

/**
 * The member of a [[Profile]] that failed.
 *
 * @param member
 *   its name in the trait
 */
enum ProfileHook(val member: String) derives CanEqual:
  case Name          extends ProfileHook("name")
  case Vocabulary    extends ProfileHook("vocabulary")
  case BundleKeys    extends ProfileHook("bundleKeys")
  case TreatsAsAsset extends ProfileHook("treatsAsAsset")
  case Relations     extends ProfileHook("relations")
  case RuleSets      extends ProfileHook("ruleSets")
  case Severities    extends ProfileHook("severities")

/**
 * A [[Profile]] hook that threw an exception, or that gave a value that breaks a rule.
 *
 * There is one failure for each profile and hook, however often the hook failed. The message is from the first time.
 */
final case class ProfileFailure(profile: String, hook: ProfileHook, message: String) derives CanEqual
