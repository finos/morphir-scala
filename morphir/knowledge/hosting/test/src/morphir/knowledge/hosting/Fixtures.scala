package morphir.knowledge.hosting

import kyo.*
import morphir.knowledge.okf.*

/** Values that more than one suite needs. Each function throws when its input is not valid, which fails the test. */
object Fixtures:

  def get[E, A](result: Result[E, A]): A =
    result match
      case Result.Success(value) => value
      case other                 => throw IllegalStateException(s"expected a success, got $other")

  def store(text: String): StorePath = get(StorePath.parse(text))

  def rule(name: String): RuleName = get(RuleName.parse(name))

  def instant(text: String): Instant = get(Instant.parse(text))

  val bundles: StorePath = store("kb/bundles")

  val rootIndex: String = "---\nokf_version: \"0.3\"\n---\n\n# Acme\n\n* [Orders](orders.md) - Text.\n"

  def concept(frontmatter: String, body: String = "Body."): String = s"---\n$frontmatter\n---\n\n$body\n"

  /** A concept without a finding of the rules of the library. */
  def note(title: String, keys: String = ""): String =
    concept(s"type: Note\ntitle: $title\ndescription: Text.\n$keys".trim)

  /** The running example of the knowledge-hosting specification. */
  val example: Map[String, String] = Map(
    "kb/bundles/acme/index.md"  -> rootIndex,
    "kb/bundles/acme/orders.md" -> concept(
      "type: Table\ntitle: Orders\ndescription: Text.",
      "See the [guide](../../../docs/guide.md)."
    ),
    "docs/guide.md" -> "# Guide\n"
  )

  def memory(files: Map[String, String], others: OtherPaths = OtherPaths.empty): KnowledgeReader =
    KnowledgeReader.memory(bundles, files.map((path, text) => (store(path), text)), others)

  def rules(profiles: Profile*): RulePlan =
    RulePlan.merge(
      Chunk(RuleSets.okfV03Conformance, RuleSets.advisory),
      PolicyLayer(sources = Chunk.from(profiles).map(RuleSource.FromProfile(_)))
    )

  val december: Instant = instant("2026-12-02T12:00:00Z")

  def plan(profiles: Profile*): CheckPlan = CheckPlan(rules(profiles*), asOf = Present(december))

  def check(
      reader: KnowledgeReader,
      plan: CheckPlan = plan(),
      history: SourceHistory = SourceHistory.none
  ): CheckResult < (Abort[HostingException] & Async) =
    Env.run(reader)(Env.run(history)(KnowledgeChecks.live)).map(_.check(plan))

  /** Each finding as the file in the store, the line, the severity and the rule. */
  def shown(result: CheckResult): List[String] =
    result.report.findings.map { finding =>
      val where = finding.subject match
        case FindingSubject.Document(key) => result.knowledge.pathOf(key).map(_.value).getOrElse(key.show)
        case FindingSubject.Stray(path)   => path.value
        case other                        => other.toString
      s"$where${finding.line.map(line => s":$line").getOrElse("")} ${finding.severity.show} ${finding.rule.value}"
    }.toList

  /** The findings of some rules as the file and the rule, without the order of their severities. */
  def found(result: CheckResult, prefix: String): List[String] =
    shown(result).map(text => s"${text.takeWhile(char => char != ' ' && char != ':')} ${text.split(' ').last}")
      .filter(_.split(' ').last.startsWith(prefix)).sorted

  /** A new directory on the disk with these files, which is deleted when the scope ends. */
  def directory(files: Map[String, String]): Path < (Sync & Scope & Abort[FileSystemException]) =
    Path.run {
      Path.tempDir("morphir-hosting").map(root =>
        Kyo.foreachDiscard(Chunk.from(files))((path, text) => at(root, path).write(text)).andThen(root)
      )
    }

  def at(root: Path, path: String): Path = path.split('/').foldLeft(root)(_ / _)

  /** Runs a program that must succeed. */
  def run(command: String*): String < (Async & Abort[CommandException]) =
    Command(command*).textWithExitCode.map((out, code) =>
      if code.toInt == 0 then out.trim else throw IllegalStateException(s"${command.mkString(" ")} gives ${code.toInt}")
    )
