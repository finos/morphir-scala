package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.{Guard, LinkTargets, PathField}

import scala.annotation.tailrec

/** What an [[Edge]] comes from. mission-control calls it `LinkOrigin`. */
enum EdgeKind derives CanEqual:

  /** A link in the body of a document (OKF v0.3 §6.1). */
  case BodyLink

  /** A frontmatter path field (§6.2): `resource`, `sources.resource` or `superseded_by`. */
  case PathField(field: String)

  /** A link that the profile with this name adds. */
  case Relation(profile: String)

/**
 * One directed edge of the [[Graph]]. mission-control has the same type.
 *
 * @param link
 *   the link as written. For a path field, it has the name of the field as text and the value as destination.
 * @param escapes
 *   whether the path leaves the bundle of `from`, even when its target is in the set
 * @param resolution
 *   how a path field resolved, which says whether it needed the root fallback of §12.1. Only a path-field edge has it.
 */
final case class Edge(
    from: DocKey,
    kind: EdgeKind,
    link: Link,
    target: Target,
    escapes: Boolean = false,
    resolution: Maybe[PathResolution] = Absent
) derives CanEqual:

  /** The line in the file of the link, or of the frontmatter key. */
  def line: Maybe[Int] = link.line

  /** Whether the target is nothing that the [[Knowledge]] knows. OKF allows such a link (§6.1). */
  def isBroken: Boolean =
    target match
      case Target.Missing(_) => true
      case _                 => false

/**
 * The directed graph of the links of a [[Knowledge]] (OKF v0.3 §6.4). It is immutable, and [[Graph.build]] makes every
 * edge one time.
 *
 * mission-control has the same type. Its `Graph::build` also takes a resolver that knows other files. Here the
 * [[Knowledge]] knows them, see [[Knowledge.withOthers]]. A link to any other path of the store is broken.
 */
final class Graph private (
    knowledge: Knowledge,
    val edges: Chunk[Edge],
    val profileFailures: Chunk[ProfileFailure]
):

  private val bySource: Map[DocKey, Chunk[Edge]] = edges.groupBy(_.from)

  private val byTarget: Map[DocKey, Chunk[Edge]] =
    edges.flatMap(edge => Graph.documentOf(edge).map(key => (key, edge)).toChunk).groupMap((key, _) => key)((_, edge) =>
      edge
    )

  /** The edges from a document: its body links in document order, the links of the profiles, then its path fields. */
  def outbound(key: DocKey): Chunk[Edge] = bySource.getOrElse(key, Chunk.empty)

  /** The edges to a document, from itself too. */
  def backlinks(key: DocKey): Chunk[Edge] = byTarget.getOrElse(key, Chunk.empty)

  /** Every edge whose target is missing. */
  def broken: Chunk[Edge] = edges.filter(_.isBroken)

  /** The documents that link to a path where the [[Knowledge]] holds nothing, for example after a file was deleted. */
  def brokenLinksTo(path: StorePath): Chunk[DocKey] =
    Chunk.from(edges.filter(_.target == Target.Missing(Present(path))).map(_.from).distinct.sorted)

  /**
   * The concepts that no other document links to. A link from a concept to itself does not count.
   *
   * @param countIndexLinks
   *   whether a link from an `index.md` counts. An index lists everything, so a concept that only an index links to is
   *   often as hard to find as one without any link.
   */
  def orphans(countIndexLinks: Boolean): Chunk[DocKey] =
    knowledge.concepts.map((placed, concept) => placed.key(concept)).filterNot { key =>
      backlinks(key).exists(edge => edge.from != key && (countIndexLinks || !Graph.isIndex(edge.from)))
    }

  /**
   * The start documents and every document that the graph connects to them within `depth` steps, sorted by key.
   *
   * The walk goes from bundle to bundle. It adds an index or a log and does not follow its edges, because those
   * documents link to most of their bundle. It does follow the edges of a start document of any kind.
   */
  def related(start: Chunk[DocKey], depth: RelatedDepth, direction: LinkDirection): Chunk[DocKey] =
    def neighbours(key: DocKey): Chunk[DocKey] =
      def outgoing = outbound(key).flatMap(edge => Graph.documentOf(edge).toChunk)
      def incoming = backlinks(key).map(_.from)
      direction match
        case LinkDirection.Outgoing => outgoing
        case LinkDirection.Incoming => incoming
        case LinkDirection.Both     => outgoing ++ incoming

    @tailrec def loop(frontier: Set[DocKey], seen: Set[DocKey], steps: Int): Set[DocKey] =
      if frontier.isEmpty || steps == 0 then seen
      else
        val next = frontier.flatMap(neighbours) -- seen
        loop(next.filterNot(key => Graph.isIndex(key) || Graph.isLog(key)), seen ++ next, steps - 1)

    Chunk.from(loop(start.toSet, start.toSet, depth.steps).toSeq.sorted)

  /** Follows `superseded_by` from a deprecated concept to the concept that replaces it now (§5.4). */
  def supersession(key: DocKey): Supersession =
    // `passed` holds the concepts before `at`, innermost first.
    @tailrec def loop(at: DocKey, passed: List[DocKey]): Supersession =
      val next =
        for
          placed  <- knowledge.bundle(at.bundle)
          concept <- placed.bundle.document(at.path)
          if concept.kind == DocKind.Concept && concept.effectiveStatus == Status.Deprecated
          value <- concept.frontmatter.supersededBy
        yield (placed, placed.bundle.resolve(at.path, value))
      next match
        case Absent                      => if passed.isEmpty then unreplaced(at) else Supersession.Current(at)
        case Present((placed, resolved)) =>
          Graph.conceptAt(placed, resolved) match
            case Absent                                                  => Supersession.Broken(at, resolved.target)
            case Present(found) if found == at || passed.contains(found) =>
              Supersession.Cycle(Chunk.from((at :: passed).reverse.dropWhile(_ != found)))
            case Present(found) => loop(found, at :: passed)
    loop(key, Nil)

  private def unreplaced(key: DocKey): Supersession =
    knowledge.document(key) match
      case Present(concept) if concept.kind == DocKind.Concept && concept.effectiveStatus == Status.Deprecated =>
        Supersession.NoReplacement
      case _ => Supersession.NotDeprecated

object Graph:

  /** Makes the edges of every readable document: its body links, the relations of the profiles, and its path fields. */
  def build(knowledge: Knowledge, profiles: Chunk[Profile] = Chunk.empty): Graph =
    val targets = LinkTargets(knowledge)
    val built   = knowledge.documents.map { (placed, document) =>
      val from = placed.key(document)

      def edge(kind: EdgeKind)(link: Link): Edge =
        val resolved = targets.resolve(placed, document, link)
        Edge(from, kind, link, resolved.target, resolved.escapes)

      val relations = profiles.map { profile =>
        val added = Guard.hook(profile, ProfileHook.Relations, Present(from.show)) {
          Result.succeed(profile.relations(placed, document))
        }
        (added.value.map(edge(EdgeKind.Relation(Guard.nameOf(profile)))), added.failures)
      }
      val edges = document.links.map(edge(EdgeKind.BodyLink)) ++ relations.flatMap((added, _) => added) ++
        pathFields(placed, document)
      (edges, relations.flatMap((_, failures) => failures))
    }
    new Graph(knowledge, built.flatMap((edges, _) => edges), Guard.once(built.flatMap((_, failures) => failures)))

  /** A path field gives an edge only when it resolves to a concept of the same bundle (§6.4). */
  private def pathFields(placed: Placed, document: Concept): Chunk[Edge] =
    if document.kind != DocKind.Concept then Chunk.empty
    else
      PathField.of(placed.bundle, document).flatMap { field =>
        conceptAt(placed, field.resolution).toChunk.map(target =>
          Edge(
            from = placed.key(document),
            kind = EdgeKind.PathField(field.field),
            link = Link(field.field, field.value, field.line),
            target = Target.Document(target),
            resolution = Present(field.resolution)
          )
        )
      }

  private def conceptAt(placed: Placed, resolution: PathResolution): Maybe[DocKey] =
    val path = resolution match
      case PathResolution.InBundle(path)                          => Present(path)
      case PathResolution.RootFallback(path)                      => Present(path)
      case PathResolution.Escapes(_) | PathResolution.External(_) => Absent
    path.flatMap(placed.bundle.document).filter(_.kind == DocKind.Concept).map(placed.key)

  private def documentOf(edge: Edge): Maybe[DocKey] =
    edge.target match
      case Target.Document(key) => Present(key)
      case _                    => Absent

  private def isIndex(key: DocKey): Boolean =
    DocKind.classify(key.path, Frontmatter.empty) match
      case DocKind.RootIndex | DocKind.SubIndex => true
      case _                                    => false

  private def isLog(key: DocKey): Boolean = DocKind.classify(key.path, Frontmatter.empty) == DocKind.Log
