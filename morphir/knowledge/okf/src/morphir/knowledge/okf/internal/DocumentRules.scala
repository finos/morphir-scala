package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.internal.Checks.{concepts, documents, info, keyLine, warning, when}
import morphir.knowledge.okf.{DocKind, Issue, Rule, StaleAfter, Status, ValidationContext}

import java.util.Locale

/** The advisory rules about one document or its frontmatter. */
private[okf] object DocumentRules:

  val rules: Chunk[Rule] = Chunk(
    warning("markdown-not-concept")(markdownNotConcept),
    warning("concept-missing-title")(missingTitle),
    warning("concept-missing-description")(missingDescription),
    warning("status-unknown")(statusUnknown),
    warning("stale-after-passed")(staleAfterPassed),
    warning("stale-after-malformed")(staleAfterMalformed),
    warning("superseded-by-not-deprecated")(supersededByNotDeprecated),
    warning("duplicate-title")(duplicateTitle),
    warning("frontmatter-duplicate-key")(duplicateKey),
    info("frontmatter-unknown-key")(unknownKey)
  )

  private def markdownNotConcept(context: ValidationContext): Chunk[Issue] =
    documents(context, DocKind.Skipped).map { (key, document) =>
      val reason = if document.hasFrontmatterBlock then "no non-empty `type`" else "no frontmatter"
      Issue.at(key, s"the Markdown file has $reason and is not a concept", Present(1))
    }

  private def missingTitle: Checks.Check = concepts((key, concept) =>
    when(concept.frontmatter.title.isEmpty)(Issue.at(key, "the concept has no `title`", Present(1)))
  )

  private def missingDescription: Checks.Check = concepts((key, concept) =>
    when(concept.frontmatter.description.isEmpty)(Issue.at(key, "the concept has no `description`", Present(1)))
  )

  private def statusUnknown: Checks.Check = concepts((key, concept) =>
    concept.frontmatter.status match
      case Present(Status.Other(text)) =>
        Chunk(Issue.at(key, s"`status: $text` is not draft, stable or deprecated", keyLine(concept, "status")))
      case _ => Chunk.empty
  )

  private def staleAfterPassed(context: ValidationContext): Chunk[Issue] = concepts((key, concept) =>
    concept.frontmatter.staleAfter match
      case Present(limit @ StaleAfter.At(instant)) if limit.isStale(context.now) =>
        Chunk(Issue.at(key, s"`stale_after: $instant` has passed", keyLine(concept, "stale_after")))
      case _ => Chunk.empty
  )(context)

  private def staleAfterMalformed: Checks.Check = concepts((key, concept) =>
    concept.frontmatter.staleAfter match
      case Present(StaleAfter.Malformed(raw)) =>
        Chunk(
          Issue.at(key, s"`stale_after: $raw` is not a valid RFC 3339 timestamp", keyLine(concept, "stale_after"))
        )
      case _ => Chunk.empty
  )

  private def supersededByNotDeprecated: Checks.Check = concepts((key, concept) =>
    when(concept.frontmatter.supersededBy.isDefined && concept.effectiveStatus != Status.Deprecated)(
      Issue.at(
        key,
        "`superseded_by` has a meaning only with `status: deprecated`",
        keyLine(concept, "superseded_by")
      )
    )
  )

  /** In one bundle and without letter case, each concept after the first one with a title. */
  private def duplicateTitle(context: ValidationContext): Chunk[Issue] =
    context.knowledge.bundles.flatMap { placed =>
      val titled = placed.bundle.concepts.flatMap(concept =>
        concept.frontmatter.title.toChunk.map(title => (placed.key(concept), title))
      )
      val first = titled.reverse.map((key, title) => (title.toLowerCase(Locale.ROOT), key)).toMap
      titled.flatMap { (key, title) =>
        val other = first(title.toLowerCase(Locale.ROOT))
        when(other != key)(Issue.at(key, s"the title `$title` is also used by ${other.path}"))
      }
    }

  private def duplicateKey(context: ValidationContext): Chunk[Issue] =
    context.knowledge.documents.flatMap((placed, document) =>
      DuplicateKey.of(document).map { duplicate =>
        val where = duplicate.in.map(outer => s" in `$outer`").getOrElse("")
        Issue.at(
          placed.key(document),
          s"the key `${duplicate.key}` is there more than one time$where, and only the last value counts",
          keyLine(document, duplicate.in.getOrElse(duplicate.key))
        )
      }
    )

  private def unknownKey(context: ValidationContext): Chunk[Issue] =
    context.knowledge.concepts.flatMap { (placed, concept) =>
      val fields = concept.frontmatter
      // The library models two keys that have a meaning only in a root index.
      val bundleKeys = fields.okfVersion.toChunk.map(_ => "okf_version") ++ fields.license.toChunk.map(_ => "license")
      (Chunk.from(fields.extensions.keys) ++ bundleKeys)
        .filterNot(context.vocabulary.knows(placed.label, _))
        .map(key =>
          Issue.at(
            placed.key(concept),
            s"the key `$key` is not in the OKF or profile vocabulary",
            keyLine(concept, key)
          )
        )
    }
