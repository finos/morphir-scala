package morphir.knowledge.okf

import kyo.*

/**
 * A bundle with its label and its root directory in the store. A link from one bundle to another has a meaning only
 * because both bundles have a place in the same store.
 *
 * In mission-control, a `Bundle` has its label and its root itself.
 */
final case class Placed(label: BundleLabel, root: StorePath, bundle: Bundle) derives CanEqual:

  /** The address of a document of this bundle. */
  def key(document: Concept): DocKey = DocKey(label, document.path)

/**
 * Files and directories of a store that belong to no bundle, such as `AGENTS.md` or `docs`.
 *
 * mission-control has a resolver function for this, which a graph calls for each link. Here the caller names the paths,
 * because a rule must not do I/O.
 */
final case class OtherPaths(files: Set[StorePath] = Set.empty, directories: Set[StorePath] = Set.empty) derives CanEqual

object OtherPaths:

  val empty: OtherPaths = OtherPaths()

/**
 * A set of bundles in one store, and the Markdown files that belong to no bundle.
 *
 * mission-control has the same type, and finds the bundles in a file tree. Here the caller places them and names the
 * strays, because the library does no I/O.
 *
 * @param others
 *   the other paths of the store that exist. A link to one of them is not broken, and no rule checks them.
 */
final class Knowledge private (val bundles: Chunk[Placed], val strays: Chunk[StorePath], val others: OtherPaths):

  private val byLabel: Map[BundleLabel, Placed] = bundles.map(placed => (placed.label, placed)).toMap

  def bundle(label: BundleLabel): Maybe[Placed] = Maybe.fromOption(byLabel.get(label))

  /** The bundle whose root is `path` or encloses it. */
  def bundleAt(path: StorePath): Maybe[Placed] = Maybe.fromOption(bundles.find(_.root.encloses(path)))

  /** The document at `key`. It is absent for a document that could not be read. See [[invalidDocuments]]. */
  def document(key: DocKey): Maybe[Concept] = bundle(key.bundle).flatMap(_.bundle.document(key.path))

  /**
   * Where a document is in the store. It is absent when no bundle here has the label. Nothing says that a file exists.
   */
  def pathOf(key: DocKey): Maybe[StorePath] = bundle(key.bundle).flatMap(_.root.resolve(key.path))

  /** The same bundles and strays, in a store that also has these paths, in place of the ones that it had before. */
  def withOthers(others: OtherPaths): Knowledge = new Knowledge(bundles, strays, others)

  /** Every readable document of every bundle: concepts, indexes, logs and the other Markdown files. */
  def documents: Chunk[(Placed, Concept)] = each(_.documents)

  /** Every concept (OKF v0.3 §3.2) of every bundle. */
  def concepts: Chunk[(Placed, Concept)] = each(_.concepts)

  /** Every document that could not be read. */
  def invalidDocuments: Chunk[(Placed, InvalidDocument)] = each(_.invalid)

  /** Only the bundle with this label, for a rule that must see no other documents. */
  private[okf] def only(label: BundleLabel): Knowledge = new Knowledge(bundle(label).toChunk, Chunk.empty, others)

  private def each[A](select: Bundle => Chunk[A]): Chunk[(Placed, A)] =
    bundles.flatMap(placed => select(placed.bundle).map(item => (placed, item)))

object Knowledge:

  /** Fails when two bundles have the same label, or when the root of one is the root of another or is inside it. */
  def apply(bundles: Chunk[Placed], strays: Chunk[StorePath] = Chunk.empty): Result[OkfError, Knowledge] =
    val pairs = bundles.zipWithIndex.flatMap((first, index) => bundles.drop(index + 1).map(second => (first, second)))
    val problems = pairs.collect {
      case (first, second) if first.label == second.label      => OkfError.DuplicateLabel(first.label)
      case (first, second) if first.root.encloses(second.root) => OkfError.NestedRoots(first.label, second.label)
      case (first, second) if second.root.encloses(first.root) => OkfError.NestedRoots(second.label, first.label)
    }
    problems.headMaybe match
      case Present(problem) => Result.fail(problem)
      case Absent           => Result.succeed(new Knowledge(bundles, strays, OtherPaths.empty))
