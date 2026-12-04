import kyo.*
import morphir.knowledge.hosting.{
  CheckPlan,
  CheckResult,
  HostingException,
  KnowledgeChecks,
  KnowledgeReader,
  MirrorPolicy,
  RecordProfile,
  RecordType,
  SourceHistory
}
import morphir.knowledge.okf
import morphir.knowledge.okf.{PolicyLayer, RuleName, RulePlan, RuleSet, RuleSets, RuleSource, StorePath}

/**
 * The checks of this repository: `kb check` and `kb intent check`.
 *
 * The rules of OKF are in `morphir-knowledge-okf`, and those of the decision and intent registers are in
 * `morphir-knowledge-hosting`, which also reads the files. This file decides which of them run and how serious they
 * are, and it shows the findings. [[KbPolicy]] has the rules of this repository only, and [[KbSync]] those of a mirror.
 *
 * Everything is offline. The checks of pinned sources run `git` in local checkouts under `.refs/`, and never reach the
 * network.
 *
 * `Severity` and `Finding` here are those of the tool, in KbModel.scala. A finding of the tool names any file, and one
 * of the library names only what a validation can be about.
 */
object KbCheck:

  /**
   * `kb check`, without the findings of [[KbSync]].
   *
   * @param refsRoot
   *   the directory with the checkouts that pinned sources are compared with. The comparison is off without it.
   * @param now
   *   the instant for `stale_after`
   */
  def run(
      kb: Kb,
      refsRoot: Option[Path],
      now: java.time.Instant,
      allowDangling: Boolean = false
  ): Seq[Finding] < (Async & Abort[Throwable]) =
    check(kb, plan(kb, now, allowDangling), refsRoot.fold(SourceHistory.none)(SourceHistory.checkouts)).map(findings)

  /** What `kb check` and `kb intent check` check. The second one is left out when no bundle has intents. */
  def plans(kb: Kb, now: java.time.Instant): Chunk[CheckPlan] =
    plan(kb, now, allowDangling = false) +: Chunk.from(KbIntent.findBundle(kb)).map(_ => intentPlan(kb, now))

  private def plan(kb: Kb, now: java.time.Instant, allowDangling: Boolean): CheckPlan =
    val mirrors = mirrorsOf(kb)
    val rules   = RulePlan.merge(
      base = Chunk(RuleSets.okfV03Conformance, RuleSets.advisory),
      policy = PolicyLayer(
        sources = Chunk(
          RuleSource.FromProfile(KbPolicy(mirrors)),
          RuleSource.FromProfile(RecordProfile(Set(RecordType.Decision), mirrors))
        ),
        severities = errors(if allowDangling then Errors.filterNot(_ == "link-broken") else Errors),
        // This repository has three rules of its own for such a file, and they are errors.
        disabled = Chunk(KbPolicy.ruleName("markdown-not-concept"))
      )
    )
    CheckPlan(rules, mirrors, Present(Instant.fromJava(now)))

  /**
   * `kb intent check`: the findings about the bundles with `intent: true`, or None when there is no such bundle.
   *
   * It reads the whole knowledge base, because a `capability` names a document of another bundle. `kb check` has the
   * rule about `status: deprecated` too, and this command is complete without it.
   */
  def intents(kb: Kb, now: java.time.Instant): Option[Seq[Finding]] < (Async & Abort[Throwable]) =
    check(kb, intentPlan(kb, now), SourceHistory.none).map { result =>
      val bundles = result.knowledge.bundles.filter(RecordProfile.intents.appliesTo).map(_.label)
      val about   = okf.Report(result.report.findings.filter(_.subject.bundle.forall(bundles.contains)))
      Option.when(bundles.nonEmpty)(findings(result.copy(report = about)))
    }

  private def intentPlan(kb: Kb, now: java.time.Instant): CheckPlan =
    val mirrors = mirrorsOf(kb)
    val only    = "superseded-by-not-deprecated"
    val rules   = RulePlan.merge(
      base = Chunk(RuleSet("okf", RuleSets.advisory.rules.filter(_.name.value == only))),
      policy = PolicyLayer(
        sources = Chunk(RuleSource.FromProfile(RecordProfile(Set(RecordType.Intent), mirrors))),
        severities = errors(Seq(only))
      )
    )
    CheckPlan(rules, mirrors, Present(Instant.fromJava(now)))

  /** The prefixes that the root index of a bundle registers for its records. */
  def registeredPrefixes(kb: Kb, bundle: okf.BundleLabel): okf.RegisteredPrefixes < (Async & Abort[Throwable]) =
    check(kb, CheckPlan(RulePlan.merge(Chunk.empty)), SourceHistory.none).map(
      _.knowledge.bundle(bundle).fold(okf.RegisteredPrefixes())(RecordProfile.intents.in(_).prefixes)
    )

  /**
   * What `kb refresh markdown` repairs. It uses the rules of `kb check`, so the two agree on what an index entry is.
   */
  def indexes(kb: Kb): Seq[Finding] < (Async & Abort[Throwable]) =
    val rules = RuleSets.advisory.rules.filter(rule => IndexRules.contains(rule.name.value))
    check(kb, CheckPlan(RulePlan.merge(Chunk(RuleSet("indexes", rules))), mirrorsOf(kb)), SourceHistory.none)
      .map(findings)

  val IndexRules: Set[String] = Set("concept-not-indexed", "index-description-drift")

  /** The rules of the library that are only warnings there. In one repository, each is nearly always a mistake. */
  private val Errors: Seq[String] = Seq(
    "link-broken",
    "link-escapes-bundle",
    "stray-markdown",
    "superseded-by-not-deprecated",
    "frontmatter-duplicate-key"
  )

  private def errors(rules: Seq[String]): Chunk[(RuleName, okf.Severity)] =
    Chunk.from(rules).map(name => (KbPolicy.ruleName(name), okf.Severity.Error))

  /**
   * The rules that a mirrored document is held to. Its text and its frontmatter are upstream's, so nobody here can
   * correct an unknown `status`. It is a list of what to keep, so a new rule of the library does not judge upstream.
   */
  val MirrorRules: Set[RuleName] = Set(
    "frontmatter-invalid",
    "frontmatter-duplicate-key",
    "concept-missing-type",
    "link-escapes-bundle",
    "link-broken-upstream",
    "concept-not-indexed",
    "source-ref-missing",
    "source-commit-drift",
    "source-path-missing"
  ).map(KbPolicy.ruleName)

  /** The store and the knowledge directory in it. The store holds `kb/`, so a path in a report starts with `kb/`. */
  def location(kb: Kb): (Path, StorePath) < Abort[Throwable] =
    Abort.get(StorePath.parse(kb.rel(kb.root / "bundles")).mapFailure(HostingException.InvalidKnowledge(_)))
      .map(directory => (Path(kb.root.parts.dropRight(1)*), directory))

  private def check(kb: Kb, plan: CheckPlan, history: SourceHistory): CheckResult < (Async & Abort[Throwable]) =
    for
      (store, directory) <- location(kb)
      checks             <- Env.run(KnowledgeReader.disk(store, directory))(Env.run(history)(KnowledgeChecks.live))
      result             <- checks.check(plan)
    yield result

  /** The trees that each `sync.yaml` names. */
  def mirrorsOf(kb: Kb): MirrorPolicy =
    val trees = kb.bundles.flatMap(_.mirrorRoot).flatMap(root => StorePath.parse(kb.rel(root)).toMaybe.toChunk)
    MirrorPolicy(Chunk.from(trees), MirrorRules)

  private def findings(result: CheckResult): Seq[Finding] =
    sorted(result.report.findings.map { found =>
      val path = found.subject match
        case okf.FindingSubject.Document(key) => result.knowledge.pathOf(key).map(_.value).getOrElse(key.show)
        case okf.FindingSubject.Stray(path)   => path.value
        case okf.FindingSubject.Pack(path)    => path
        case okf.FindingSubject.Profile(name) => s"(profile $name)"
        case okf.FindingSubject.Configuration => "(configuration)"
      val severity = found.severity match
        case okf.Severity.Error   => Severity.Error
        case okf.Severity.Warning => Severity.Warn
        case okf.Severity.Info    => Severity.Info
      Finding(severity, found.rule.value, path, found.line.toOption, found.message, found.hint.toOption)
    })

  /** The order of a report: severity, path, line and rule. */
  def sorted(findings: Seq[Finding]): Seq[Finding] =
    findings.sortBy(f => (f.severity.ordinal, f.path, f.line.getOrElse(0), f.check))

  // ---------------------------------------------------------------- time

  private val Day      = raw"\d{4}-\d{2}-\d{2}".r
  private val DateTime = raw"\d{4}-\d{2}-\d{2}[Tt].*(?:[Zz]|[+-]\d{2}:\d{2})".r

  /** The instant to measure staleness at: `--now`, else the start of the `--date` day in UTC, else the clock. */
  def resolveNow(
      now: Option[String],
      date: Option[String],
      clock: java.time.Instant
  ): Either[String, java.time.Instant] =
    def read(text: String, problem: String): Either[String, java.time.Instant] =
      okf.StaleAfter.parse(text) match
        case okf.StaleAfter.At(instant)  => Right(instant.toJava)
        case okf.StaleAfter.Malformed(_) => Left(problem)
    (now, date) match
      case (Some(raw @ DateTime()), _) => read(raw, s"--now `$raw` is not a valid date-time")
      case (Some(raw), _)              => Left(s"--now `$raw` is not an RFC 3339 date-time with an offset")
      case (None, Some(raw @ Day()))   => read(raw, s"--date `$raw` is not a valid date")
      case (None, Some(raw))           => Left(s"--date `$raw` is not a YYYY-MM-DD date")
      case (None, None)                => Right(clock)

  // ---------------------------------------------------------------- git

  /** Current HEAD of a local checkout, or None when it is not a git repository. */
  def gitHead(repo: Path): Option[String] < (Async & Abort[Throwable]) =
    Abort.run[Throwable](
      Command("git", "-C", KbPath.render(repo), "rev-parse", "HEAD").textWithExitCode
    ).map {
      // Validate by shape rather than by exit code: `kyo.Process.ExitCode` is opaque, and a successful
      // `git rev-parse HEAD` is exactly one 40-character hex SHA. Anything else means "not a git checkout".
      case Result.Success((out, _)) if out.trim.matches("[0-9a-f]{40}") => Some(out.trim)
      case _                                                            => None
    }

  // ---------------------------------------------------------------- rendering

  def renderText(findings: Seq[Finding], verbose: Boolean): String =
    val shown = if verbose then findings else findings.filter(_.severity != Severity.Info)
    val sb    = StringBuilder()
    shown.foreach { f =>
      sb ++= f"${f.severity.label}%-5s  ${f.check}%-26s  ${f.location}\n"
      sb ++= s"       ${f.message}\n"
      f.hint.foreach(h => sb ++= s"       hint: $h\n")
    }
    val e = findings.count(_.severity == Severity.Error)
    val w = findings.count(_.severity == Severity.Warn)
    val i = findings.count(_.severity == Severity.Info)
    if shown.isEmpty then sb ++= "no findings\n"
    sb ++= s"\n$e error(s), $w warning(s), $i info"
    if !verbose && i > 0 then sb ++= " (hidden; pass --verbose)"
    sb ++= "\n"
    sb.toString

  def renderJson(findings: Seq[Finding]): String =
    ujson.write(
      ujson.Obj(
        "errors"   -> findings.count(_.severity == Severity.Error),
        "warnings" -> findings.count(_.severity == Severity.Warn),
        "infos"    -> findings.count(_.severity == Severity.Info),
        "findings" -> ujson.Arr.from(findings.map { f =>
          ujson.Obj(
            "severity" -> f.severity.label,
            "check"    -> f.check,
            "path"     -> f.path,
            "line"     -> f.line.map(l => ujson.Num(l.toDouble)).getOrElse(ujson.Null),
            "message"  -> f.message,
            "hint"     -> f.hint.map(ujson.Str(_)).getOrElse(ujson.Null)
          )
        })
      ),
      indent = 2
    ) + "\n"
