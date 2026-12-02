package morphir.knowledge.okf

import kyo.*

/** How serious a [[Finding]] is, from the most serious to the least. */
enum Severity derives CanEqual:
  case Error, Warning, Info

  /** The short form that mission-control's reports and rule packs use: `error`, `warn` or `info`. */
  def show: String =
    this match
      case Error   => "error"
      case Warning => "warn"
      case Info    => "info"

/**
 * What a [[Finding]] is about. The cases are in the order in which findings sort. mission-control has the same type.
 */
enum FindingSubject derives CanEqual:

  /** The [[ValidationConfig]], or another part of the configuration of the run. */
  case Configuration

  /** A rule pack, by the path that the caller gave for it. The path is text to show, and can be outside the store. */
  case Pack(path: String)

  /** A [[morphir.knowledge.okf.Profile]], by name. */
  case Profile(name: String)

  /** A document of a bundle. */
  case Document(key: DocKey)

  /** A Markdown file that belongs to no bundle. */
  case Stray(path: StorePath)

  /** The document, when the subject is one. */
  def document: Maybe[DocKey] =
    this match
      case Document(key) => Present(key)
      case _             => Absent

  /** The bundle of the document, when the subject is one. */
  def bundle: Maybe[BundleLabel] = document.map(_.bundle)

object FindingSubject:

  /** Subjects sort by kind, then by bundle label, then by path or name. */
  given Ordering[FindingSubject] = Ordering.by { subject =>
    subject match
      case Configuration => (subject.ordinal, "", "")
      case Pack(path)    => (subject.ordinal, "", path)
      case Profile(name) => (subject.ordinal, "", name)
      case Document(key) => (subject.ordinal, key.bundle.value, key.path)
      case Stray(path)   => (subject.ordinal, "", path.value)
  }

/** What a [[Rule]] reports. Validation adds the name of the rule and the severity, which gives a [[Finding]]. */
final case class Issue(
    subject: FindingSubject,
    line: Maybe[Int],
    message: String,
    hint: Maybe[String] = Absent
) derives CanEqual

object Issue:

  /** An issue about a document of a bundle. */
  def at(document: DocKey, message: String, line: Maybe[Int] = Absent, hint: Maybe[String] = Absent): Issue =
    Issue(FindingSubject.Document(document), line, message, hint)

/**
 * One result of a validation.
 *
 * @param line
 *   the line in the file, counted from 1 and frontmatter included
 * @param hint
 *   what to do about it
 */
final case class Finding(
    severity: Severity,
    rule: RuleName,
    subject: FindingSubject,
    line: Maybe[Int],
    message: String,
    hint: Maybe[String] = Absent
) derives CanEqual

object Finding:

  /** Findings sort by severity, then subject, then line, then rule name, then message. One without a line is first. */
  given Ordering[Finding] =
    Ordering.by(finding =>
      (finding.severity.ordinal, finding.subject, finding.line.getOrElse(0), finding.rule, finding.message)
    )
