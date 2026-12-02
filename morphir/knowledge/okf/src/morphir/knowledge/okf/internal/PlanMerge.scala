package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  BundleLabel,
  EffectiveRules,
  Finding,
  FindingSubject,
  Issue,
  LayerOrigin,
  PackLoad,
  PackRule,
  PlannedRule,
  PolicyLayer,
  Profile,
  Rule,
  RuleLayer,
  RuleName,
  RuleSet,
  RuleSource,
  Severity,
  ValidationConfig
}

/**
 * Merges rule layers. The messages and the decisions are those of mission-control's `RulePlan::merge`.
 *
 * mission-control has one list of rules, and a bundle layer in it changes the rules of every bundle. Here the merge
 * keeps a list for each bundle that has a layer, and one for everything else. Each change goes to the lists that its
 * layer covers.
 */
private[okf] object PlanMerge:

  /** The layer, the source in the layer, and the rule in the source, so that the order is that of the layers. */
  private type OfferId = (Int, Int, Int)

  /**
   * A rule as a layer gives it.
   *
   * @param id
   *   different for each, also when two layers give the same rule
   * @param subject
   *   what a finding about the rule itself is about, such as a check that fails
   */
  private final case class Offer(
      id: OfferId,
      rule: Rule,
      subject: FindingSubject,
      planned: PlannedRule
  )

  /** A rule in one list, with what the layers did to it there. */
  private final case class Entry(offer: Offer, planned: PlannedRule)

  /** The list for a bundle, or the one for everything else. */
  private final case class View(bundle: Maybe[BundleLabel], entries: Chunk[Entry]):

    def find(name: RuleName): Maybe[PlannedRule] =
      Maybe.fromOption(entries.map(_.planned).find(_.name == name))

    def isActive(name: RuleName): Boolean = find(name).exists(_.isActive)

    def updated(name: RuleName)(change: PlannedRule => PlannedRule): View =
      copy(entries =
        entries.map(entry =>
          if entry.planned.name == name then entry.copy(planned = change(entry.planned)) else entry
        )
      )

  private final case class Note(rule: OwnRule, issue: Issue) derives CanEqual

  /**
   * What one change did to one list.
   *
   * @param found
   *   whether the list has the rule that the change names. A command line can name a rule that only one bundle has, and
   *   then the notes from the other lists do not count.
   */
  private final case class Outcome(view: View, notes: Chunk[Note] = Chunk.empty, found: Boolean = true)

  /** What a layer gives, read one time. */
  private final case class Contribution(
      origin: LayerOrigin,
      profile: Profile,
      definitions: Definitions,
      offers: Chunk[Offer],
      problems: Chunk[Issue]
  )

  /** Everything that validation needs to run a plan. */
  final class Merged private[PlanMerge] (
      views: Chunk[View],
      contributions: Chunk[Contribution],
      notes: Chunk[Note],
      val config: ValidationConfig
  ):

    def defaults: EffectiveRules = effective(Absent)

    def forBundle(label: BundleLabel): EffectiveRules = effective(viewOf(Present(label)))

    private def effective(bundle: Maybe[BundleLabel]): EffectiveRules =
      EffectiveRules(views.filter(_.bundle == bundle).flatMap(_.entries).map(_.planned))

    private def viewOf(bundle: Maybe[BundleLabel]): Maybe[BundleLabel] = bundle.filter(labels.contains)

    private val labels: Set[BundleLabel] = views.flatMap(_.bundle.toChunk).toSet

    def findings: Chunk[Finding] = notes.flatMap(note => note.rule.findings(config, Chunk(note.issue)))

    /** The profiles, for the links that they add. */
    def profiles: Chunk[Profile] = contributions.map(_.profile).distinct

    /** The definitions for every bundle, and those for one bundle. */
    def definitions: Definitions.Scoped =
      val (local, global) = contributions.map(part => (part.origin, part.definitions)).partitionMap {
        case (LayerOrigin.BundleLayer(label), definitions) => Left((label, definitions))
        case (_, definitions)                              => Right(definitions)
      }
      Definitions.Scoped(global.foldLeft(Definitions.empty)(_ ++ _), Chunk.from(local))

    /**
     * Each rule one time, in the order of the layers. A rule that is off in some bundles still runs over all of them,
     * because a check over several documents must see them all, and its findings in those bundles do not count.
     */
    def rules: Chunk[ScheduledRule] =
      val entries = views.flatMap(view => view.entries.map(entry => (view.bundle, entry)))
      Chunk.from(entries.groupBy((_, entry) => entry.offer.id).toSeq.sortBy((id, _) => id)).map { (_, uses) =>
        val offer      = uses(0)._2.offer
        val severities = uses.collect {
          case (bundle, entry) if entry.planned.isActive => (bundle, entry.planned.severity)
        }.toMap
        ScheduledRule(
          offer.subject,
          offer.rule,
          severities.nonEmpty,
          // A finding that is not about a document has the severity of the layer that defines the rule.
          bundle => Maybe.fromOption(severities.get(viewOf(bundle.orElse(bundleOf(offer.planned.definedIn)))))
        )
      }

  def merge(base: Chunk[RuleSet], policy: PolicyLayer, layers: Chunk[RuleLayer]): Merged =
    val (ofBundles, ofCommands) = layers.partition(layer => bundleOf(layer.origin).isDefined)
    val ordered                 = ofBundles ++ ofCommands
    val labels                  = ofBundles.flatMap(layer => bundleOf(layer.origin).toChunk).distinct
    val config                  = ValidationConfig(policy.severities.toMap, policy.disabled.toSet, policy.options)

    def read(layer: Int, origin: LayerOrigin, sources: Chunk[RuleSource]): Chunk[Contribution] =
      sources.zipWithIndex.map((source, index) =>
        contribution(origin, source, policy.overridable.toSet, (layer, index, _))
      )

    val ofPolicy = read(1, LayerOrigin.PolicyRoot, policy.sources)
    val ofLayers = ordered.zipWithIndex.map((layer, index) => (layer, read(index + 2, layer.origin, layer.sources)))
    val start    = Merge((Absent +: labels.map(Present(_))).map(View(_, Chunk.empty)), Chunk.empty)
    val root     = ofPolicy.foldLeft(baseOffers(base).foldLeft(start)(_.add(_)))(_.addAll(_)).configured(config)
    val end      = ofLayers.foldLeft(root) { case (merge, (layer, contributions)) =>
      contributions.foldLeft(merge)(_.addAll(_, config)).change(layer)
    }
    val names = end.views.flatMap(_.entries.map(_.planned.name)).toSet
    Merged(
      end.views,
      ofPolicy ++ ofLayers.flatMap((_, contributions) => contributions),
      // Two layers can have the same invalid pack.
      end.notes.distinct,
      config.copy(severities = config.severities -- names, disabled = config.disabled -- names)
    )

  private def baseOffers(base: Chunk[RuleSet]): Chunk[Offer] =
    base.zipWithIndex.flatMap((set, setIndex) =>
      set.rules.zipWithIndex.map { (rule, index) =>
        val planned = plannedRule(rule, rule.severity, set.name, LayerOrigin.PolicyRoot, overridable = true)
        Offer((0, setIndex, index), rule, FindingSubject.Configuration, planned)
      }
    )

  private def plannedRule(
      rule: Rule,
      severity: Severity,
      source: String,
      layer: LayerOrigin,
      overridable: Boolean
  ): PlannedRule =
    PlannedRule(
      name = rule.name,
      description = Absent,
      defaultSeverity = severity,
      severity = severity,
      severityLayer = Absent,
      source = source,
      definedIn = layer,
      overridable = overridable,
      replaces = Absent,
      replacedBy = Absent,
      disabledBy = Absent
    )

  /** Reads a source. A pack that a caller wrapped as a profile is still a pack. */
  private def contribution(
      origin: LayerOrigin,
      source: RuleSource,
      overridable: Set[RuleName],
      id: Int => OfferId
  ): Contribution =
    val profile = source match
      case RuleSource.FromProfile(profile) => profile
      case RuleSource.FromPack(load)       => load.profile
    val definitions = Definitions.read(Chunk(profile))
    val subject     = PackProfile.subjectOf(profile)
    profile match
      case wrapped: PackProfile =>
        wrapped.load match
          case PackLoad.Loaded(pack) =>
            val offers = pack.rules.zipWithIndex.map { (rule, index) =>
              val scoped  = PackRules.toRule(rule, bundleOf(origin))
              val planned = plannedPackRule(rule, scoped, pack.origin.value, origin, overridable)
              Offer(id(index), scoped, subject, planned)
            }
            Contribution(origin, profile, definitions, offers, Chunk.empty)
          case PackLoad.Invalid(path, error) =>
            Contribution(origin, profile, definitions, Chunk.empty, Chunk(PackProfile.invalid(path, error)))
      case _ =>
        val offers = definitions.ruleSets.flatMap((_, set) => set.rules).zipWithIndex.map { (rule, index) =>
          val severity = definitions.severities.getOrElse(rule.name, rule.severity)
          val planned  =
            plannedRule(rule, severity, Guard.nameOf(profile), origin, overridable = overridable.contains(rule.name))
          Offer(id(index), bundleOf(origin).map(inBundle(rule, _)).getOrElse(rule), subject, planned)
        }
        Contribution(origin, profile, definitions, offers, Chunk.empty)

  /** Only a pack of the policy root can say that its own rule is overridable. */
  private def plannedPackRule(
      pack: PackRule,
      rule: Rule,
      source: String,
      origin: LayerOrigin,
      overridable: Set[RuleName]
  ): PlannedRule =
    val marked = overridable.contains(pack.name) || (origin == LayerOrigin.PolicyRoot && pack.overridable)
    plannedRule(rule, pack.severity, source, origin, marked)
      .copy(description = pack.description, replaces = pack.replaces)

  private def bundleOf(origin: LayerOrigin): Maybe[BundleLabel] =
    origin match
      case LayerOrigin.BundleLayer(label)                   => Present(label)
      case LayerOrigin.PolicyRoot | LayerOrigin.CommandLine => Absent

  /** A rule in code sees only the documents of the bundle, and the whole graph. */
  private def inBundle(rule: Rule, label: BundleLabel): Rule =
    rule.copy(check =
      context =>
        rule.check(context.copy(knowledge = context.knowledge.only(label))).filter(_.subject.bundle.forall(_ == label))
    )

  private final case class Merge(views: Chunk[View], notes: Chunk[Note]):

    /** Makes one change in each list that the layer covers. */
    private def each(origin: LayerOrigin)(change: View => Outcome): Merge =
      val outcomes = views.map(view =>
        if bundleOf(origin).forall(label => view.bundle.contains(label)) then Present(change(view)) else Absent
      )
      val made     = outcomes.flatMap(_.toChunk)
      val relevant = if made.exists(_.found) then made.filter(_.found) else made
      Merge(
        views.zip(outcomes).map((view, outcome) => outcome.map(_.view).getOrElse(view)),
        notes ++ relevant.flatMap(_.notes).distinct
      )

    /** The policy root can change any rule without a finding. */
    def configured(config: ValidationConfig): Merge =
      copy(views = views.map(view => view.copy(entries = view.entries.map(configure(_, config)))))

    private def configure(entry: Entry, config: ValidationConfig): Entry =
      val planned  = entry.planned
      val severity = Maybe.fromOption(config.severities.get(planned.name))
      entry.copy(planned =
        planned.copy(
          severity = severity.getOrElse(planned.severity),
          severityLayer = severity.map(_ => LayerOrigin.PolicyRoot).orElse(planned.severityLayer),
          disabledBy =
            if config.disabled.contains(planned.name) then Present(LayerOrigin.PolicyRoot) else planned.disabledBy
        )
      )

    def addAll(contribution: Contribution, config: ValidationConfig = ValidationConfig.empty): Merge =
      val problems = contribution.problems.map(Note(OwnRule.PackInvalid, _))
      contribution.offers.foldLeft(copy(notes = notes ++ problems))(_.add(_, config))

    def add(offer: Offer, config: ValidationConfig = ValidationConfig.empty): Merge =
      val entry = configure(Entry(offer, offer.planned), config)
      each(offer.planned.definedIn)(view =>
        view.find(offer.planned.name) match
          case Present(existing) => Outcome(view, definedAgain(offer.planned, existing))
          case Absent            =>
            val outcome = offer.planned.replaces.map(replace(view, offer, _)).getOrElse(Outcome(view))
            outcome.copy(view = outcome.view.copy(entries = outcome.view.entries :+ entry))
      )

    private def definedAgain(rule: PlannedRule, existing: PlannedRule): Chunk[Note] =
      refused(
        s"${rule.definedIn.show} defines the rule `${rule.name.value}` again in ${rule.source}; " +
          s"${existing.source} already defines it. Use `replaces` to replace a rule."
      )

    private def replace(view: View, offer: Offer, old: RuleName): Outcome =
      val name = offer.planned.name
      if view.isActive(old) then Outcome(view.updated(old)(_.copy(replacedBy = Present(name))))
      else
        val issue = Issue(
          offer.subject,
          Absent,
          s"the rule `${name.value}` replaces `${old.value}`, but no active rule in a layer below has that name"
        )
        Outcome(view, Chunk(Note(OwnRule.PackInvalid, issue)), found = false)

    /** Applies the severities and the disabled rules of a layer below the policy root. */
    def change(layer: RuleLayer): Merge =
      val changed = layer.severities.foldLeft(this) { case (merge, (name, severity)) =>
        merge.each(layer.origin)(setSeverity(_, layer.origin, name, severity))
      }
      layer.disabled.foldLeft(changed)((merge, name) => merge.each(layer.origin)(turnOff(_, layer.origin, name)))

    private def setSeverity(view: View, layer: LayerOrigin, name: RuleName, severity: Severity): Outcome =
      val who = layer.show
      if isOfMerge(name) then
        Outcome(view, refused(s"$who cannot change `${name.value}`; only the configuration can"))
      else
        view.find(name) match
          case Absent =>
            Outcome(view, refused(s"$who changes `${name.value}`, but no active rule has that name"), found = false)
          case Present(rule) if severity.ordinal <= rule.severity.ordinal || rule.overridable =>
            Outcome(view.updated(name)(_.copy(severity = severity, severityLayer = Present(layer))))
          case Present(rule) =>
            Outcome(
              view,
              refused(
                s"$who cannot lower `${name.value}` from ${rule.severity.show} to ${severity.show}: " +
                  "the configuration does not mark it as overridable"
              )
            )

    private def turnOff(view: View, layer: LayerOrigin, name: RuleName): Outcome =
      val who = layer.show
      if isOfMerge(name) then
        Outcome(view, refused(s"$who cannot turn off `${name.value}`; only the configuration can"))
      else if !view.isActive(name) then
        Outcome(view, refused(s"$who turns off `${name.value}`, but no active rule has that name"), found = false)
      else if !view.find(name).exists(_.overridable) then
        Outcome(
          view,
          refused(s"$who cannot turn off `${name.value}`: the configuration does not mark it as overridable")
        )
      else
        val issue = Issue(FindingSubject.Configuration, Absent, s"$who turns off `${name.value}`")
        Outcome(view.updated(name)(_.copy(disabledBy = Present(layer))), Chunk(Note(OwnRule.RuleDisabled, issue)))

  private def isOfMerge(name: RuleName): Boolean = OwnRule.OfMerge.exists(_.name == name)

  private def refused(message: String): Chunk[Note] =
    Chunk(Note(OwnRule.OverrideRefused, Issue(FindingSubject.Configuration, Absent, message)))
