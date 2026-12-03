package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{
  Concept, DocKey, Knowledge, Link, LinkKind, OkfPath, PathResolution, Placed, StorePath, Target
}

/** Resolves the destinations of links against everything that a [[Knowledge]] holds. */
private[okf] final class LinkTargets(knowledge: Knowledge):

  /** The files that belong to no bundle. */
  private val unplaced: Set[StorePath] = knowledge.strays.toSet ++ knowledge.others.files

  private val directories: Set[StorePath] =
    val roots = knowledge.bundles.map(_.root)
    val files = knowledge.bundles.flatMap(placed => placed.bundle.paths.flatMap(placed.root.resolve(_).toChunk))
    val named = roots ++ Chunk.from(knowledge.others.directories)
    (named ++ (named ++ files ++ Chunk.from(unplaced)).flatMap(_.ancestors)).toSet

  def resolve(from: Placed, document: Concept, link: Link): LinkTargets.Resolved =
    link.kind match
      case LinkKind.External => LinkTargets.Resolved(Target.External(link.destination), escapes = false)
      case LinkKind.Anchor   => LinkTargets.Resolved(Target.Anchor(link.destination.drop(1)), escapes = false)
      case LinkKind.BundleRooted | LinkKind.Relative =>
        // An empty destination is a link that nobody completed, not a link from the document to itself.
        if OkfPath.pathOf(link.destination).isEmpty then LinkTargets.Resolved(Target.Missing(Absent), escapes = false)
        else
          OkfPath.locate(document.path, link.destination) match
            case PathResolution.InBundle(path)     => located(from, path, escapes = false)
            case PathResolution.RootFallback(path) => located(from, path, escapes = false)
            case PathResolution.Escapes(path)      => located(from, path, escapes = true)
            case PathResolution.External(uri)      => LinkTargets.Resolved(Target.External(uri), escapes = false)

  private def located(from: Placed, path: String, escapes: Boolean): LinkTargets.Resolved =
    val inStore = from.root.resolve(path)
    LinkTargets.Resolved(inStore.flatMap(heldAt).getOrElse(Target.Missing(inStore)), escapes)

  private def heldAt(path: StorePath): Maybe[Target] =
    val inBundle = knowledge.bundleAt(path).flatMap { placed =>
      val file = placed.root.bundlePath(path)
      if placed.bundle.containsDocument(file) then Present(Target.Document(DocKey(placed.label, file)))
      else if placed.bundle.containsAsset(file) then Present(Target.Asset(path))
      else Absent
    }
    inBundle.orElse {
      if unplaced.contains(path) then Present(Target.Asset(path))
      else if directories.contains(path) then Present(Target.Directory(path))
      else Absent
    }

private[okf] object LinkTargets:

  final case class Resolved(target: Target, escapes: Boolean) derives CanEqual
