package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.internal.Checks.{concepts, keyLine, warning}
import morphir.knowledge.okf.{Edge, Issue, LinkKind, OkfWarning, PathResolution, Rule, ValidationContext}

/** The advisory rules about links, path fields and sources. */
private[okf] object LinkRules:

  val rules: Chunk[Rule] = Chunk(
    warning("link-broken")(linkBroken),
    warning("link-escapes-bundle")(linkEscapesBundle),
    warning("path-field-v02-fallback")(pathFieldFallback),
    warning("citation-unresolved")(citationUnresolved),
    warning("source-incomplete")(sourceIncomplete),
    warning("source-duplicate-id")(sourceDuplicateId)
  )

  private def linkBroken(context: ValidationContext): Chunk[Issue] =
    edges(context).filter(_.isBroken).map(edge =>
      Issue.at(edge.from, s"the link to `${edge.link.destination}` does not resolve", edge.line)
    )

  /** A relative link such as `../shared/glossary.md` is how one bundle links to another, so it is not a problem. */
  private def linkEscapesBundle(context: ValidationContext): Chunk[Issue] =
    edges(context).filter(edge => edge.escapes && edge.link.kind == LinkKind.BundleRooted).map(edge =>
      Issue.at(edge.from, s"the link to `${edge.link.destination}` leaves the bundle", edge.line)
    )

  /** The edges from the documents of the context, which can be fewer than those of the graph. */
  private def edges(context: ValidationContext): Chunk[Edge] =
    context.knowledge.documents.flatMap((placed, document) => context.graph.outbound(placed.key(document)))

  /**
   * This does not read the edges of the graph, because a path field that resolves to an asset or an index has no edge
   * (OKF v0.3 §6.4), and it needs a new value as much as one that resolves to a concept.
   */
  private def pathFieldFallback(context: ValidationContext): Chunk[Issue] =
    context.knowledge.concepts.flatMap { (placed, concept) =>
      PathField.of(placed.bundle, concept).flatMap(field =>
        field.resolution match
          case PathResolution.RootFallback(path) =>
            Chunk(
              Issue.at(
                placed.key(concept),
                s"`${field.field}: ${field.value}` resolves only from the bundle root, to `$path`, by the v0.2 fallback",
                field.line.orElse(Present(1)),
                Present(s"Write it as `/${field.value}` or relative to this file.")
              )
            )
          case _ => Chunk.empty
      )
    }

  private def citationUnresolved: Checks.Check = concepts((key, concept) =>
    concept.citations.filter(_.source.isEmpty).distinctBy(_.label).map(citation =>
      Issue.at(key, s"footnote `[^${citation.label}]` has no `sources` entry with that `id`", citation.line)
    )
  )

  private def sourceIncomplete: Checks.Check = concepts((key, concept) =>
    concept.warnings.collect { case OkfWarning.SourceWithoutResource(index) =>
      Issue.at(key, s"`sources[$index]` requires a `resource` field", keyLine(concept, "sources"))
    }
  )

  private def sourceDuplicateId: Checks.Check = concepts { (key, concept) =>
    val ids = concept.frontmatter.sources.flatMap(_.id.toChunk)
    Chunk.from(ids.diff(ids.distinct)).map(id =>
      Issue.at(key, s"duplicate `sources[].id` value `$id`", keyLine(concept, "sources"))
    )
  }
