package morphir.knowledge.okf

import kyo.*
import morphir.knowledge.okf.internal.Guard

/** What the frontmatter of the bundle-root `index.md` says about the whole bundle (OKF v0.3 §8.1). */
final case class BundleMetadata(
    okfVersion: Maybe[String] = Absent,
    title: Maybe[String] = Absent,
    description: Maybe[String] = Absent,
    license: Maybe[String] = Absent
) derives CanEqual

object BundleMetadata:

  val empty: BundleMetadata = BundleMetadata()

  def of(rootIndex: Frontmatter): BundleMetadata =
    BundleMetadata(
      okfVersion = rootIndex.okfVersion,
      title = rootIndex.title,
      description = rootIndex.description,
      license = rootIndex.license
    )

/** A `.md` file that could not be read: its frontmatter is not a YAML mapping, or its Markdown does not parse. */
final case class InvalidDocument(path: String, error: OkfError) derives CanEqual

/**
 * An OKF bundle: a slug and the files it holds, sorted by role (v0.3 §3). Each list is in path order.
 *
 * @param index
 *   the root `index.md`, which a bundle need not have (§8)
 * @param skipped
 *   the `.md` files that are not reserved and have no non-empty `type`, such as `README.md` (§3.2)
 * @param assets
 *   the bundle-relative paths of the files whose names do not end in `.md`, and of the Markdown files that a profile
 *   treats as assets
 * @param profileFailures
 *   the profiles that could not classify a file. Validation reports them.
 */
final case class Bundle(
    slug: String,
    metadata: BundleMetadata = BundleMetadata.empty,
    index: Maybe[Concept] = Absent,
    logs: Chunk[Concept] = Chunk.empty,
    subIndexes: Chunk[Concept] = Chunk.empty,
    concepts: Chunk[Concept] = Chunk.empty,
    skipped: Chunk[Concept] = Chunk.empty,
    assets: Chunk[String] = Chunk.empty,
    invalid: Chunk[InvalidDocument] = Chunk.empty,
    profileFailures: Chunk[ProfileFailure] = Chunk.empty
) derives CanEqual:

  /** Every readable document in path order: the concepts, the indexes, the logs and the skipped files. */
  lazy val documents: Chunk[Concept] =
    Chunk.from((index.toChunk ++ logs ++ subIndexes ++ concepts ++ skipped).sortBy(_.path))

  /** The readable document at a bundle path, with or without a leading `/`. */
  def document(path: String): Maybe[Concept] = Maybe.fromOption(byPath.get(path.stripPrefix("/")))

  /** Whether the bundle has a file at a bundle path, with or without a leading `/`. The file can be unreadable. */
  def contains(path: String): Boolean = containsDocument(path) || containsAsset(path)

  /**
   * Resolves the value of a path field in the file at `from`, against the files and the version of this bundle (§6).
   */
  def resolve(from: String, value: String): PathResolution =
    OkfPath.resolve(from, value, metadata.okfVersion, contains)

  private lazy val byPath: Map[String, Concept] =
    documents.map(document => (document.path.stripPrefix("/"), document)).toMap

  private lazy val invalidPaths: Set[String] = invalid.map(_.path.stripPrefix("/")).toSet

  private lazy val assetPaths: Set[String] = assets.map(_.stripPrefix("/")).toSet

  private[okf] def paths: Chunk[String] = documents.map(_.path) ++ invalid.map(_.path) ++ assets

  private[okf] def containsAsset(path: String): Boolean = assetPaths.contains(path.stripPrefix("/"))

  private[okf] def containsDocument(path: String): Boolean =
    val relative = path.stripPrefix("/")
    byPath.contains(relative) || invalidPaths.contains(relative)

object Bundle:

  /**
   * Builds a bundle from in-memory files. Filesystem loading is later work.
   *
   * One unreadable document does not fail the bundle: it is in [[Bundle.invalid]], and the others are read as usual. A
   * path with a segment that starts with `.` is not part of the bundle (§3.2).
   *
   * @param files
   *   the text of each file by bundle-relative path, such as `index.md` or `design/foo.md`
   * @param assetPaths
   *   the paths of files that have no text, such as images. A key of `files` that does not end in `.md` is an asset
   *   too. A path that ends in `.md` is ignored here, because such a file is never an asset.
   */
  def parse(slug: String, files: Map[String, String], assetPaths: Iterable[String] = Nil): Result[OkfError, Bundle] =
    load(slug, files, assetPaths, Chunk.empty)

  /**
   * Builds a bundle as [[parse]] does, where a profile can make an asset of a Markdown file. See
   * [[Profile.treatsAsAsset]].
   *
   * A profile cannot add a file under a path segment that starts with `.`, because it is not part of the bundle (§3.2).
   */
  def load(
      slug: String,
      files: Map[String, String],
      assetPaths: Iterable[String],
      profiles: Chunk[Profile]
  ): Result[OkfError, Bundle] =
    val visible       = Chunk.from(files.filterNot((path, _) => isHidden(path)).toSeq.sortBy((path, _) => path))
    val visibleAssets = Chunk.from(assetPaths).filterNot(isHidden)
    val markdown      = Chunk.from((visible.map((path, _) => path) ++ visibleAssets).filter(isMarkdown).distinct.sorted)
    val classified    = markdown.map(path => (path, classifyAsset(path, profiles)))
    val markdownAsset =
      classified.collect { case (path, classification) if classification.value.nonEmpty => path }.toSet

    def isAsset(path: String): Boolean = !isMarkdown(path) || markdownAsset.contains(path)

    val documents = visible.filterNot((path, _) => isAsset(path))
    val assets    = visible.map((path, _) => path).filter(isAsset) ++ visibleAssets.filter(isAsset)
    val parsed    = documents.map((path, source) => (path, Concept.parse(path, source)))
    parsed.collectFirst { case (_, Result.Panic(error)) => error } match
      case Some(error) => Result.Panic(error)
      case None        =>
        val read                  = parsed.collect { case (_, Result.Success(document)) => document }
        def ofKind(kind: DocKind) = read.filter(_.kind == kind)
        val index                 = Maybe.fromOption(ofKind(DocKind.RootIndex).headOption)
        Result.succeed(
          Bundle(
            slug = slug,
            metadata = index.map(root => BundleMetadata.of(root.frontmatter)).getOrElse(BundleMetadata.empty),
            index = index,
            logs = ofKind(DocKind.Log),
            subIndexes = ofKind(DocKind.SubIndex),
            concepts = ofKind(DocKind.Concept),
            skipped = ofKind(DocKind.Skipped),
            assets = Chunk.from(assets.distinct.sorted),
            invalid = parsed.collect { case (path, Result.Failure(error)) => InvalidDocument(path, error) },
            profileFailures = Guard.once(classified.flatMap((_, classification) => classification.failures))
          )
        )

  /** The contribution holds an item for each profile that treats the file as an asset. */
  private def classifyAsset(path: String, profiles: Chunk[Profile]): Guard.Contribution[Unit] =
    val answers = profiles.map(profile =>
      Guard.hook(profile, ProfileHook.TreatsAsAsset, Present(path)) {
        Result.succeed(if profile.treatsAsAsset(path) then Chunk(()) else Chunk.empty)
      }
    )
    Guard.Contribution(answers.flatMap(_.value), answers.flatMap(_.failures))

  private def isMarkdown(path: String): Boolean = path.endsWith(".md")

  private def isHidden(path: String): Boolean = path.split('/').exists(_.startsWith("."))
