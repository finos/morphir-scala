package morphir.knowledge.hosting.internal

import kyo.*
import morphir.knowledge.hosting.{HostingException, PinnedSource, SourceHistory, SourceState}
import morphir.knowledge.okf.*

/** Compares the pinned sources of the concepts with the history of the host. */
private[hosting] object SourceChecks:

  def findings(knowledge: Knowledge, history: SourceHistory): Chunk[Finding] < (Abort[HostingException] & Async) =
    val pinned = knowledge.concepts.flatMap { (placed, concept) =>
      concept.frontmatter.sources.flatMap(source => PinnedSource.parse(source.resource).toChunk).distinct
        .map(source => (placed.key(concept), concept.lineOfKey("sources"), source))
    }
    // Many documents can name one file, and an answer can need a process.
    Kyo.foreach(pinned.map((_, _, source) => source).distinct)(source =>
      history.find(source).map(state => (source, state))
    ).map { states =>
      val known = states.toMap
      pinned.flatMap((key, line, source) =>
        known.get(source).toList.flatMap(problems(source, _)).map((rule, severity, message, hint) =>
          Finding(severity, rule, FindingSubject.Document(key), line, message, Present(hint))
        )
      )
    }

  private val RefMissing: RuleName  = named("source-ref-missing")
  private val Drift: RuleName       = named("source-commit-drift")
  private val PathMissing: RuleName = named("source-path-missing")

  private def named(text: String): RuleName =
    RuleName.parse(text).getOrElse(throw IllegalArgumentException(s"`$text` is not a rule name"))

  private def problems(source: PinnedSource, state: SourceState): Chunk[(RuleName, Severity, String, String)] =
    state match
      case SourceState.Unknown    => Chunk.empty
      case SourceState.NoCheckout =>
        Chunk((
          RefMissing,
          Severity.Info,
          s"there is no checkout of ${source.name} to compare this source with",
          "Add a checkout, so that the source can be verified."
        ))
      case SourceState.Checkout(commit, hasPath) =>
        val drift = commit.filterNot(agrees(source.commit, _)).toChunk.map(head =>
          (
            Drift,
            Severity.Warning,
            s"the source is pinned at ${head8(source.commit)}, and the checkout of ${source.name} is at ${head8(head)}",
            "Read the source again and update the concept, or accept that the pin is historical."
          )
        )
        val missing = source.path.filterNot(_ => hasPath).toChunk.map(path =>
          (
            PathMissing,
            Severity.Warning,
            s"the checkout of ${source.name} does not have `$path`",
            "The file moved, or was deleted upstream. The pinned URL still resolves on GitHub."
          )
        )
        drift ++ missing

  /** A pin can be a short commit. */
  private def agrees(pinned: String, head: String): Boolean = head.startsWith(pinned) || pinned.startsWith(head)

  private def head8(commit: String): String = commit.take(8)
