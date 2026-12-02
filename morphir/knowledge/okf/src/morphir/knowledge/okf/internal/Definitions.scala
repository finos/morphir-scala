package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{KeyDefinition, Profile, ProfileFailure, ProfileHook, RuleName, RuleSet, Severity}

/** A key that two profiles define differently. `place` says where the key is, for example `key`. */
private[okf] final case class KeyConflict(place: String, key: String, first: String, second: String)

/** What the profiles of a run define for validation, without the hooks that failed. */
private[okf] final case class Definitions(
    vocabulary: Chunk[KeyDefinition],
    bundleKeys: Chunk[KeyDefinition],
    ruleSets: Chunk[(String, RuleSet)],
    severities: Map[RuleName, Severity],
    conflicts: Chunk[KeyConflict],
    failures: Chunk[ProfileFailure]
)

private[okf] object Definitions:

  /** The contribution of each profile for one hook, with the name of the profile. */
  private type Read[A] = Chunk[(profile: String, read: Guard.Contribution[A])]

  def read(profiles: Chunk[Profile]): Definitions =
    def each[A](hook: ProfileHook)(call: Profile => Result[String, Chunk[A]]): Read[A] =
      profiles.map(profile => (Guard.nameOf(profile), Guard.hook(profile, hook)(call(profile))))

    val names      = each(ProfileHook.Name)(profile => Result.succeed(Chunk(profile.name)))
    val vocabulary = each(ProfileHook.Vocabulary)(profile => checkedKeys(profile.vocabulary))
    val bundleKeys = each(ProfileHook.BundleKeys)(profile => checkedKeys(profile.bundleKeys))
    val ruleSets   = each(ProfileHook.RuleSets)(profile => Result.succeed(profile.ruleSets))
    val severities = each(ProfileHook.Severities)(profile => checkedNames(profile.severities))
    Definitions(
      vocabulary = values(vocabulary).map((_, definition) => definition),
      bundleKeys = values(bundleKeys).map((_, definition) => definition),
      ruleSets = values(ruleSets),
      // The last entry of a name wins in `toMap`, and the first profile has to win.
      severities = values(severities).map((_, entry) => entry).reverse.toMap,
      conflicts = conflicts("key", values(vocabulary)) ++ conflicts("bundle key", values(bundleKeys)),
      failures = failures(names) ++ failures(vocabulary) ++ failures(bundleKeys) ++ failures(ruleSets) ++
        failures(severities)
    )

  private def values[A](read: Read[A]): Chunk[(String, A)] =
    read.flatMap(entry => entry.read.value.map(value => (entry.profile, value)))

  private def failures[A](read: Read[A]): Chunk[ProfileFailure] = read.flatMap(_.read.failures)

  private val Key = "[A-Za-z0-9_][A-Za-z0-9_.-]*".r

  private def checkedKeys(definitions: Chunk[KeyDefinition]): Result[String, Chunk[KeyDefinition]] =
    Result.collect(definitions.map(definition =>
      if Key.matches(definition.key) then Result.succeed(definition)
      else Result.fail(s"`${definition.key}` is not a frontmatter key")
    )).map(Chunk.from(_))

  private def checkedNames(severities: Chunk[(String, Severity)]): Result[String, Chunk[(RuleName, Severity)]] =
    Result.collect(severities.map((name, severity) =>
      RuleName.parse(name).map(parsed => (parsed, severity)).mapFailure(_.show)
    )).map(Chunk.from(_))

  /** Compares each definition of a key with the first one of the run. */
  private def conflicts(place: String, defined: Chunk[(String, KeyDefinition)]): Chunk[KeyConflict] =
    val first = defined.reverse.map((profile, definition) => (definition.key, (profile, definition))).toMap
    defined.flatMap { (profile, definition) =>
      first.get(definition.key) match
        case Some((other, expected)) if expected != definition =>
          Chunk(KeyConflict(place, definition.key, other, profile))
        case _ => Chunk.empty
    }
