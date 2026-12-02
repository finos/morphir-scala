package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{Concept, DocKey, DocKind, Issue, Rule, RuleName, Severity, ValidationContext}

/** What the built-in rules have in common. */
private[okf] object Checks:

  type Check = ValidationContext => Chunk[Issue]

  def error(name: String)(check: Check): Rule = Rule(RuleName.builtin(name), Severity.Error, check)

  def warning(name: String)(check: Check): Rule = Rule(RuleName.builtin(name), Severity.Warning, check)

  def info(name: String)(check: Check): Rule = Rule(RuleName.builtin(name), Severity.Info, check)

  /** Checks each concept of every bundle by itself. */
  def concepts(check: (DocKey, Concept) => Chunk[Issue]): Check =
    context => context.knowledge.concepts.flatMap((placed, concept) => check(placed.key(concept), concept))

  /** The documents of one kind of every bundle. */
  def documents(context: ValidationContext, kind: DocKind): Chunk[(DocKey, Concept)] =
    context.knowledge.documents.collect {
      case (placed, document) if document.kind == kind => (placed.key(document), document)
    }

  /** The line of a frontmatter key. Without one, the finding is about the frontmatter, which starts on line 1. */
  def keyLine(document: Concept, key: String): Maybe[Int] = document.lineOfKey(key).orElse(Present(1))

  /** The issue when the condition holds. */
  def when(condition: Boolean)(issue: => Issue): Chunk[Issue] = if condition then Chunk(issue) else Chunk.empty
