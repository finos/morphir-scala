package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  BundleLabel,
  FieldKey,
  FindingSubject,
  KeyDefinition,
  Profile,
  ProfileFailure,
  ProfileHook,
  RuleName,
  RuleSet,
  Severity,
  Vocabulary
}

/** A profile in a finding. */
private[okf] final case class Contributor(name: String, subject: FindingSubject) derives CanEqual

/** A key that two profiles define differently. `place` says where the key is, for example `key`. */
private[okf] final case class KeyConflict(place: String, key: String, first: Contributor, second: Contributor)
    derives CanEqual

/** What the profiles of a run define for validation, without the hooks that failed. */
private[okf] final case class Definitions(
    vocabulary: Chunk[(Contributor, KeyDefinition)],
    bundleKeys: Chunk[(Contributor, KeyDefinition)],
    ruleSets: Chunk[(Contributor, RuleSet)],
    severities: Map[RuleName, Severity],
    failures: Chunk[ProfileFailure]
):

  /** The definitions of more profiles, which come after these. */
  def ++(next: Definitions): Definitions =
    Definitions(
      vocabulary ++ next.vocabulary,
      bundleKeys ++ next.bundleKeys,
      ruleSets ++ next.ruleSets,
      // The first profile that gives a severity wins.
      next.severities ++ severities,
      failures ++ next.failures
    )

private[okf] object Definitions:

  val empty: Definitions = Definitions(Chunk.empty, Chunk.empty, Chunk.empty, Map.empty, Chunk.empty)

  /**
   * The definitions of a run.
   *
   * @param local
   *   the definitions that count in one bundle only. A label can be there more than one time.
   */
  final case class Scoped(global: Definitions, local: Chunk[(BundleLabel, Definitions)] = Chunk.empty):

    private val all: Definitions = local.map((_, definitions) => definitions).foldLeft(global)(_ ++ _)

    private val ofBundles: Chunk[(BundleLabel, Definitions)] =
      local.map((label, _) => label).distinct.map(label =>
        (label, local.collect { case (`label`, definitions) => definitions }.foldLeft(empty)(_ ++ _))
      )

    def vocabulary: Vocabulary =
      ofBundles.foldLeft(Vocabulary.okf.withKeys(keys(global.vocabulary), keys(all.bundleKeys))) {
        case (known, (label, definitions)) => known.withKeys(label, keys(definitions.vocabulary))
      }

    /** Two bundles can define one key differently, because each definition counts in its own bundle only. */
    def conflicts: Chunk[KeyConflict] =
      val inBundles = ofBundles.map((_, definitions) => global ++ definitions)
      (Definitions.conflicts("bundle key", all.bundleKeys) ++
        (global +: inBundles).flatMap(scope => Definitions.conflicts("key", scope.vocabulary))).distinct

    def failures: Chunk[ProfileFailure] = all.failures

    private def keys(defined: Chunk[(Contributor, KeyDefinition)]): Chunk[KeyDefinition] =
      defined.map((_, definition) => definition)

  /** The contribution of each profile for one hook. */
  private type Read[A] = Chunk[(profile: Contributor, read: Guard.Contribution[A])]

  def read(profiles: Chunk[Profile]): Definitions =
    def each[A](hook: ProfileHook)(call: Profile => Result[String, Chunk[A]]): Read[A] =
      profiles.map(profile =>
        (Contributor(Guard.nameOf(profile), PackProfile.subjectOf(profile)), Guard.hook(profile, hook)(call(profile)))
      )

    val names      = each(ProfileHook.Name)(profile => Result.succeed(Chunk(profile.name)))
    val vocabulary = each(ProfileHook.Vocabulary)(profile => checkedKeys(profile.vocabulary))
    val bundleKeys = each(ProfileHook.BundleKeys)(profile => checkedKeys(profile.bundleKeys))
    val ruleSets   = each(ProfileHook.RuleSets)(profile => Result.succeed(profile.ruleSets))
    val severities = each(ProfileHook.Severities)(profile => checkedNames(profile.severities))
    Definitions(
      vocabulary = values(vocabulary),
      bundleKeys = values(bundleKeys),
      ruleSets = values(ruleSets),
      // The last entry of a name wins in `toMap`, and the first profile has to win.
      severities = values(severities).map((_, entry) => entry).reverse.toMap,
      failures = failures(names) ++ failures(vocabulary) ++ failures(bundleKeys) ++ failures(ruleSets) ++
        failures(severities)
    )

  private def values[A](read: Read[A]): Chunk[(Contributor, A)] =
    read.flatMap(entry => entry.read.value.map(value => (entry.profile, value)))

  private def failures[A](read: Read[A]): Chunk[ProfileFailure] = read.flatMap(_.read.failures)

  private def checkedKeys(definitions: Chunk[KeyDefinition]): Result[String, Chunk[KeyDefinition]] =
    Result.collect(definitions.map(definition =>
      FieldKey.parse(definition.key).map(_ => definition).mapFailure(_.show)
    )).map(Chunk.from(_))

  private def checkedNames(severities: Chunk[(String, Severity)]): Result[String, Chunk[(RuleName, Severity)]] =
    Result.collect(severities.map((name, severity) =>
      RuleName.parse(name).map(parsed => (parsed, severity)).mapFailure(_.show)
    )).map(Chunk.from(_))

  /** Compares each definition of a key with the first one of the run. */
  private def conflicts(place: String, defined: Chunk[(Contributor, KeyDefinition)]): Chunk[KeyConflict] =
    val first = defined.reverse.map((profile, definition) => (definition.key, (profile, definition))).toMap
    defined.flatMap { (profile, definition) =>
      first.get(definition.key) match
        case Some((other, expected)) if expected != definition =>
          Chunk(KeyConflict(place, definition.key, other, profile))
        case _ => Chunk.empty
    }
