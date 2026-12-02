package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  Concept,
  DocKey,
  DocKind,
  InvalidDocument,
  Issue,
  OkfError,
  Rule,
  RuleName,
  Severity,
  ValidationContext
}

/** The checks of OKF v0.3 §11.1. Each one is mission-control's check of the same name. */
private[okf] object ConformanceRules:

  val rules: Chunk[Rule] = Chunk(
    error("frontmatter-invalid")(frontmatterInvalid),
    error("subindex-has-frontmatter")(withFrontmatter(
      DocKind.SubIndex,
      "a sub-index has frontmatter",
      "Only the root index can have frontmatter."
    )),
    error("log-has-frontmatter")(withFrontmatter(
      DocKind.Log,
      "`log.md` must not have frontmatter",
      "Remove the YAML frontmatter block from `log.md`."
    )),
    error("log-undated-section")(undatedSections)
  )

  private def error(name: String)(check: ValidationContext => Chunk[Issue]): Rule =
    Rule(RuleName.builtin(name), Severity.Error, check)

  private def frontmatterInvalid(context: ValidationContext): Chunk[Issue] =
    context.knowledge.invalidDocuments.map((placed, document) => invalid(DocKey(placed.label, document.path), document))

  private def invalid(key: DocKey, document: InvalidDocument): Issue =
    document.error match
      case OkfError.InvalidFrontmatter(message, _, line) =>
        Issue.at(
          key,
          s"invalid frontmatter: $message",
          line.orElse(Present(1)),
          Present("Fix the YAML between the `---` lines.")
        )
      // No other rule can see such a document, so it must not go without a finding.
      case other => Issue.at(key, s"the document cannot be read: ${other.show}")

  private def withFrontmatter(kind: DocKind, message: String, hint: String)(context: ValidationContext): Chunk[Issue] =
    documents(context, kind).collect {
      case (key, document) if document.hasFrontmatterBlock => Issue.at(key, message, Present(1), Present(hint))
    }

  private def undatedSections(context: ValidationContext): Chunk[Issue] =
    documents(context, DocKind.Log).flatMap((key, log) =>
      LogSection.of(log).filter(_.date.isEmpty).map(section =>
        Issue.at(key, s"the log section `${section.heading}` is not a `YYYY-MM-DD` date", section.line)
      )
    )

  private def documents(context: ValidationContext, kind: DocKind): Chunk[(DocKey, Concept)] =
    context.knowledge.documents.collect {
      case (placed, document) if document.kind == kind => (placed.key(document), document)
    }
